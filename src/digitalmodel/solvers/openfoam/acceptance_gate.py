"""CFD acceptance gate (#5909): four checks a CFD case passes before any result is reported.

A wrong boundary condition, too much numerical dissipation or a bad post-processing
gradient does not crash a solver; it gives clean numbers that are wrong. A surrogate
pushed outside its training data gives smooth, confident, wrong answers. The gate
makes each case state four things in its run record, and refuses the case when one
of them is missing or fails:

1. **Balance closure** (:func:`balance_check`). Mass, energy or momentum in against
   out, within a stated, finite, nonnegative limit per case type
   (:data:`BALANCE_LIMITS`). The balance is recomputed from its terms, and a
   recorded balance that disagrees with its own terms is refused. A run that fails is kept as a failed diagnostic and is never
   used in a grid study or a comparison. Every run has its own name.
2. **Numerical uncertainty** (:func:`grid_check`). Three-mesh grid convergence index
   by the procedure of Celik et al. (2008), J. Fluids Eng. 130(7) 078001, through
   :func:`digitalmodel.verification.grid_convergence`: representative size h
   (eq. 1 in 3-D, eq. 2 in 2-D), observed order p (iterated for unequal ratios),
   extrapolated value and fine-grid GCI with Fs = 1.25 (eq. 7). The observed order is
   always reported. Oscillatory or diverging triplets, and triplets whose GCI is not
   finite (a fine-grid value of 0), give no GCI and fail. The order used for u_num is
   capped at the scheme's formal order so an unusually high observed order cannot
   shrink the uncertainty. Each of the three meshes names its own run, and that run
   must have passed check 1.
3. **Comparison error** (:func:`validation_check`). ASME V&V 20-2009 comparison
   error E = S - D and u_val = sqrt(u_num^2 + u_input^2 + u_D^2), per quantity, with
   S the fine-grid value that u_num belongs to. Every reference states its kind.
   Against an **experiment** this is a validation: the model error is estimated to
   lie in E +/- k u_val (minimum and default k = 2), assuming independent error sources; it is
   an estimate, not a guaranteed bound. Against a **numerical benchmark** (another
   calculation, which can share the same modelling error) it is a code-to-code
   verification only, and no model-error or physical-validation claim is made. Every
   quantity of the grid study is compared, or is named a diagnostic and excluded
   from the verdict.
4. **Surrogates and lookup tables** (:class:`RangeGuard`, :func:`baseline_check`).
   A query outside the training range of any input, or naming an input the table
   was not trained on, is refused (or, in flag mode, answered with a loud warning
   and a flag in the record). A surrogate is compared with a strong baseline only:
   the full solver at the same point. The gate takes the solver value from the
   case's own grid record of the named quantity, and requires the query to be the
   point the case ran at; when either cannot be established (no query, no point,
   or a guard with no trained input), the comparison is withheld.

:func:`gate` runs the four checks in order and returns the record the run report
(#4836) shows. Its verdict is ``accepted`` only when no check fails or is withheld
and every comparison is against an experiment; ``verified`` when the only
comparisons are against numerical benchmarks; ``rejected`` otherwise, including a
case that mixes the two kinds (both quantity records are kept).

Limits and choices that are local to this gate, not taken from a standard, are
labelled as such in :data:`BALANCE_LIMITS` and in the function docstrings.
"""

from __future__ import annotations

import math
import numbers
import warnings
from collections.abc import Set
from dataclasses import dataclass, field
from decimal import Decimal
from typing import Iterable, Mapping, Sequence

from digitalmodel.verification import FS_THREE_MESH, GridConvergenceError, grid_convergence

__all__ = [
    "BALANCE_LIMITS", "BalanceLimit", "EXPERIMENT", "NUMERICAL_BENCHMARK", "STRONG_BASELINE", "VERIFIED",
    "OutOfTrainingRange", "OutOfTrainingRangeWarning", "RangeGuard", "balance_check", "baseline_check", "gate",
    "grid_check", "representative_size", "validation_check",
]

PASS, FAIL, WITHHELD, NA, FLAGGED = "pass", "fail", "withheld", "n/a", "flagged"
#: Status of a comparison against a numerical benchmark: verified, not validated.
VERIFIED = "verified (not validated)"
#: Kinds of reference a comparison may use.
EXPERIMENT = "experiment"
NUMERICAL_BENCHMARK = "numerical benchmark"
REFERENCE_KINDS = (EXPERIMENT, NUMERICAL_BENCHMARK)
LEVELS = ("fine", "medium", "coarse")

#: Celik et al. (2008) refinement ratio guidance.
CELIK_MIN_RATIO = 1.3
#: Local policy. A case may increase the default coverage, never reduce it.
MIN_COVERAGE_FACTOR = 2.0
#: A recorded balance may differ from the one recomputed from its rounded terms by this much
#: (percentage points). Local choice: six significant figures on each term give < 1e-3.
RECORD_TOLERANCE_PCT_POINTS = 5e-3
#: Two values are "the same" solver result, or the same query point, within this relative tolerance.
SAME_VALUE_REL = 1e-9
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
    """A finite real number: Python or NumPy int and float types; never a bool."""
    try:
        if not isinstance(x, numbers.Real) or isinstance(x, bool) or not math.isfinite(x):
            return False
        # Do not let adjacent integer readings collapse to the same recorded float.
        if isinstance(x, numbers.Integral):
            return int(float(x)) == int(x)
        return float(x) != 0 or x == 0
    except OverflowError:
        return False


def _named(value) -> bool:
    return isinstance(value, str) and bool(value.strip())


def _decimal(value: float) -> Decimal:
    """Compare stated decimal readings without cancellation at inclusive limits."""
    return Decimal(str(float(value)))


def _percent(value: float, reference: float) -> float:
    ref = _decimal(reference)
    return float(100 * (_decimal(value) - ref) / ref)


def _three_finite(seq) -> list[float] | None:
    """Three finite reals as floats, or None for a missing, short, long or non-finite column."""
    if seq is None or isinstance(seq, (str, bytes, bytearray, Mapping, Set)):
        return None
    try:
        vals = list(seq)
    except TypeError:
        return None
    if len(vals) != 3 or not all(_finite(v) for v in vals):
        return None
    return [float(v) for v in vals]


def _num(x):
    """Copy a scalar to JSON, using null for unrepresentable readings."""
    if isinstance(x, numbers.Real) and not isinstance(x, bool):
        return float(x) if _finite(x) else None
    if isinstance(x, str):
        return str(x)
    return x if isinstance(x, bool) else None


def _as_record(seq):
    """A JSON-friendly copy of an input column for the record (NumPy scalars become floats)."""
    if seq is None or isinstance(seq, (str, bytes, bytearray)):
        return _num(seq)
    try:
        return [_num(v) for v in seq]
    except TypeError:
        return _num(seq)


def _as_point(m) -> dict | None:
    """A JSON-friendly copy of a query or point mapping, or None when it is not a mapping."""
    return {str(k) if isinstance(k, str) else k: _num(v) for k, v in m.items()} if isinstance(m, Mapping) else None


def _same(a: float, b: float) -> bool:
    if not (_finite(a) and _finite(b)):
        return False
    x, y = _decimal(a), _decimal(b)
    return abs(x - y) <= _decimal(SAME_VALUE_REL) * max(abs(x), abs(y))


def _same_point(a: Mapping, b: Mapping) -> bool:
    if not isinstance(a, Mapping) or not isinstance(b, Mapping) or set(a) != set(b):
        return False
    return all(_same(a[k], b[k]) for k in a)


# --------------------------------------------------------------------------- 1. balance closure

def balance_check(case_type: str, inflow: float, outflow: float, recorded_pct: float | None = None,
                  limits: Mapping[str, BalanceLimit] | None = None) -> dict:
    """Balance of one run: imbalance = 100 (outflow - inflow) / inflow, in percent.

    ``inflow`` and ``outflow`` are magnitudes of the same quantity (W of heat, kg/s of
    mass). ``recorded_pct`` is the balance the run record states; only its magnitude
    is compared, because records differ in sign convention.
    """
    limits = BALANCE_LIMITS if limits is None else limits
    out = {"case_type": _num(case_type), "inflow": _num(inflow), "outflow": _num(outflow),
           "recorded_pct": _num(recorded_pct), "imbalance_pct": None, "limit_pct": None, "limit_source": None,
           "quantity": None}
    lim = limits.get(case_type) if _named(case_type) and isinstance(limits, Mapping) else None
    if lim is None:
        return {**out, "status": FAIL, "reason": f"no stated balance limit for case type {case_type!r}"}
    if not isinstance(lim, BalanceLimit):
        return {**out, "status": FAIL, "reason": f"the limit for {case_type!r} is not a BalanceLimit: {lim!r}"}
    if not _named(lim.quantity) or not _named(lim.source):
        return {**out, "status": FAIL, "reason": "balance limit needs a quantity and a source"}
    out.update(limit_pct=_num(lim.limit_pct), limit_source=lim.source, quantity=lim.quantity)
    # A NaN limit compares False with everything, so it would pass any imbalance.
    if not (_finite(lim.limit_pct) and lim.limit_pct >= 0):
        return {**out, "status": FAIL,
                "reason": f"balance limit must be finite and >= 0; got {lim.limit_pct!r}"}
    if not (_finite(inflow) and _finite(outflow)):
        return {**out, "status": FAIL, "reason": "balance term missing or not finite"}
    if inflow <= 0 or outflow < 0:
        return {**out, "status": FAIL, "reason": "balance terms must be positive magnitudes"}
    pct = _percent(outflow, inflow)
    if not math.isfinite(pct):
        return {**out, "status": FAIL, "reason": "balance percentage is not finite"}
    out["imbalance_pct"] = pct
    if recorded_pct is not None:
        if not _finite(recorded_pct) or (
            abs(abs(_decimal(recorded_pct)) - abs(_decimal(pct))) > _decimal(RECORD_TOLERANCE_PCT_POINTS)
        ):
            return {**out, "status": FAIL,
                    "reason": f"recorded balance {recorded_pct} % does not match its terms ({pct:.6g} %)"}
    if abs(pct) > float(lim.limit_pct):
        return {**out, "status": FAIL,
                "reason": f"{lim.quantity} balance {pct:.4g} % is outside +/-{lim.limit_pct} %"}
    return {**out, "status": PASS, "reason": f"{lim.quantity} balance {pct:.4g} % within +/-{lim.limit_pct} %"}


# --------------------------------------------------------------------------- 2. three-mesh GCI

def representative_size(cells: int, extent: float, dims: int = 3) -> float:
    """Celik et al. (2008): h = (V / N)^(1/3) in 3-D (eq. 1), (A / N)^(1/2) in 2-D (eq. 2)."""
    ok_cells = isinstance(cells, numbers.Integral) and _finite(cells) and cells > 0
    if not ok_cells or not (_finite(extent) and extent > 0) or dims not in (2, 3):
        raise ValueError(f"need cells > 0, extent > 0 and dims 2 or 3; got {cells}, {extent}, {dims}")
    per_cell = float(extent) / int(cells)
    if per_cell == 0:  # Underflow before taking the root.
        return float(extent) ** (1.0 / dims) / int(cells) ** (1.0 / dims)
    return per_cell ** (1.0 / dims)


def grid_check(h: Sequence[float], f: Sequence[float], formal_order: float = 2.0,
               fs: float = FS_THREE_MESH) -> dict:
    """Three-mesh GCI of one quantity; ``h`` and ``f`` ordered fine, medium, coarse.

    ``u_num`` is the absolute fine-grid GCI (Celik et al. 2008, eq. 7, Fs = 1.25) with
    the order capped at ``formal_order``. The gate requires fs >= 1.25.
    Taking the GCI itself as u_num, with no division by an
    expansion factor, is a local, conservative choice. A missing, short or
    non-finite column fails, and so does a GCI that is not finite (a fine-grid
    value of 0 makes the relative GCI undefined).
    """
    out = {"h": _as_record(h), "f": _as_record(f), "formal_order": _num(formal_order), "observed_order": None,
           "extrapolated": None, "gci_fine_pct": None, "gci_fine_capped_pct": None, "u_num": None,
           "r21": None, "r32": None, "warnings": []}
    if not (_finite(formal_order) and formal_order > 0):
        return {**out, "status": FAIL, "reason": f"formal order must be finite and > 0; got {formal_order!r}"}
    if not (_finite(fs) and fs >= FS_THREE_MESH):
        return {**out, "status": FAIL, "reason": f"GCI safety factor must be finite and >= {FS_THREE_MESH}"}
    fs = float(fs)
    hh, ff = _three_finite(h), _three_finite(f)
    if hh is None or ff is None:
        return {**out, "status": FAIL, "reason": "grid column missing, not three values, or not finite"}
    out.update(h=hh, f=ff)
    try:
        g = grid_convergence(hh, ff, fs=fs)
    except (GridConvergenceError, ArithmeticError) as exc:
        return {**out, "status": FAIL, "reason": f"GCI not established: {exc}"}
    out.update(observed_order=g.p, r21=g.r21, r32=g.r32)
    if g.oscillatory:
        return {**out, "status": FAIL,
                "reason": f"oscillatory convergence (observed order {g.p:.3g} is a diagnostic only)"}
    p_used = min(g.p, float(formal_order))
    denominator = g.r21**p_used - 1.0
    if denominator <= 0:
        return {**out, "status": FAIL, "reason": "capped GCI denominator is zero"}
    capped = 100 * fs * (g.e21_pct / 100) / denominator
    # Use the absolute correction directly. A percentage round trip can move an inclusive limit by one ulp.
    u_num = fs * abs(g.f[1] - g.f[0]) / denominator
    if g.f[0] == 0 or not all(math.isfinite(x) for x in (g.f_ext, g.gci_fine_pct, capped, u_num)):
        return {**out, "status": FAIL,
                "reason": f"GCI not finite (fine-grid value {g.f[0]:.6g}; the relative GCI divides by it), "
                          f"although the observed order is {g.p:.3g}"}
    if u_num <= 0:
        return {**out, "status": FAIL, "reason": "nonzero mesh change gave zero numerical uncertainty"}
    out.update(extrapolated=g.f_ext, gci_fine_pct=g.gci_fine_pct, gci_fine_capped_pct=capped, u_num=u_num)
    if min(g.r21, g.r32) < CELIK_MIN_RATIO:
        out["warnings"].append(f"refinement ratio {min(g.r21, g.r32):.3f} below the 1.3 Celik et al. recommend")
    if g.p > formal_order:
        out["warnings"].append(f"observed order {g.p:.3g} above the formal order {formal_order}; u_num uses "
                               f"the formal order")
    return {**out, "status": PASS, "reason": f"monotone, observed order {g.p:.3g}, GCI fine {capped:.3g} %"}


# --------------------------------------------------------------------------- 3. V&V 20 comparison

def validation_check(S: float, D: float, u_num: float | None, u_input: float | None, u_D: float | None,
                     k: float = MIN_COVERAGE_FACTOR, required_abs: float | None = None,
                     reference_kind: str | None = None) -> dict:
    """ASME V&V 20 comparison of one quantity.

    E = S - D; u_val = sqrt(u_num^2 + u_input^2 + u_D^2), assuming the three error
    sources are independent. ``reference_kind`` must be :data:`EXPERIMENT` or
    :data:`NUMERICAL_BENCHMARK`.

    - Experiment: a validation. The model error is estimated to lie in
      E +/- k u_val (an estimate, not a guaranteed bound); ``model_error_resolved``
      is True when |E| > k u_val. Status ``pass``.
    - Numerical benchmark: a code-to-code verification. The same arithmetic gives
      ``benchmark_difference_interval``; no model-error claim is made, because two
      solutions can share the same physical modelling error. Status :data:`VERIFIED`.

    The gate requires finite k >= 2 for both reference kinds.
    With ``required_abs`` (None, or finite and >= 0) the check fails when the bound
    |E| + k u_val exceeds it.
    """
    out = {"S": _num(S), "D": _num(D), "u_num": _num(u_num), "u_input": _num(u_input), "u_D": _num(u_D),
           "k": _num(k), "reference_kind": _num(reference_kind)}
    if u_num is None:
        return {**out, "status": WITHHELD, "reason": "no numerical uncertainty u_num (grid check did not pass)"}
    if not isinstance(reference_kind, str) or reference_kind not in REFERENCE_KINDS:
        return {**out, "status": FAIL,
                "reason": f"reference_kind must be {EXPERIMENT!r} or {NUMERICAL_BENCHMARK!r}; got {reference_kind!r}"}
    for name, val in (("S", S), ("D", D)):
        if not _finite(val):
            return {**out, "status": FAIL, "reason": f"{name} missing or not finite"}
    for name, val in (("u_num", u_num), ("u_input", u_input), ("u_D", u_D)):
        if not _finite(val) or val < 0:
            return {**out, "status": FAIL, "reason": f"{name} must be stated, finite and >= 0; got {val!r}"}
    if not (_finite(k) and k >= MIN_COVERAGE_FACTOR):
        return {**out, "status": FAIL,
                "reason": f"coverage factor k must be finite and >= {MIN_COVERAGE_FACTOR:g}; got {k!r}"}
    if required_abs is not None and not (_finite(required_abs) and required_abs >= 0):
        return {**out, "status": FAIL,
                "reason": f"required_abs must be None (no requirement) or finite and >= 0; got {required_abs!r}"}
    S, D, k = float(S), float(D), float(k)  # plain floats: a NumPy k would make the flags np.bool_
    E = float(_decimal(S) - _decimal(D))
    u_val = math.hypot(u_num, u_input, u_D)
    width = float(_decimal(k) * _decimal(u_val))
    interval = [E - width, E + width]
    pct = _percent(S, D) if D else None
    if not all(map(math.isfinite, interval)) or (pct is not None and not math.isfinite(pct)):
        return {**out, "status": FAIL, "reason": "comparison error or interval is not finite"}
    resolved = abs(E) > width
    experiment = reference_kind == EXPERIMENT
    res = {**out, "S": S, "D": D, "E": E, "E_pct_of_D": pct, "u_val": u_val,
           "model_error_interval": interval if experiment else None,
           "model_error_resolved": resolved if experiment else None,
           "benchmark_difference_interval": None if experiment else interval,
           "benchmark_difference_resolved": None if experiment else resolved}
    if required_abs is not None:
        res["required_abs"] = float(required_abs)
        # Subtract the larger term first so even a tiny positive excess at the limit is detected.
        smaller, larger = sorted((_decimal(abs(E)), _decimal(width)))
        if smaller > _decimal(required_abs) - larger:
            return {**res, "status": FAIL,
                    "reason": f"|E| + {k:g} u_val = {abs(E) + width:.7g} exceeds the required {required_abs}"}
    if experiment:
        word = "resolved" if resolved else "not resolved above the validation uncertainty"
        return {**res, "status": PASS,
                "reason": f"E = {E:.4g}, u_val = {u_val:.4g}; model error {word} (estimate; independent error "
                          f"sources assumed)"}
    word = "outside" if resolved else "within"
    return {**res, "status": VERIFIED,
            "reason": f"E = {E:.4g}, u_val = {u_val:.4g}; the difference from the numerical benchmark is {word} "
                      f"{k:g} u_val: a code-to-code verification, not a physical validation"}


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
        if not isinstance(samples, Iterable) or not isinstance(inputs, Iterable) or isinstance(inputs, (str, bytes)):
            raise ValueError("expected training samples and input names")
        rows, inputs = list(samples), list(inputs)
        if not rows or not inputs:
            raise ValueError("no training samples or inputs")
        ranges = {}
        for key in inputs:
            if not _named(key) or any(not isinstance(r, Mapping) or not _finite(r.get(key)) for r in rows):
                raise ValueError(f"training input {key!r} missing or not a finite real")
            vals = [float(r[key]) for r in rows]
            ranges[key] = (min(vals), max(vals))
        return cls(name, ranges, mode, {"samples": len(rows)})

    def check(self, query: Mapping[str, float]) -> dict:
        """Pass only a nonempty query inside a nonempty training range: with no trained
        input, or no query, there is nothing to match and the check fails."""
        head = {"guard": self.name, "query": _as_point(query)}
        ranges = self.ranges if isinstance(self.ranges, Mapping) else {}
        if not ranges:
            return {**head, "outside": {}, "status": FAIL,
                    "reason": "the guard states no trained input, so no query can be inside its range"}
        if not isinstance(query, Mapping) or not query:
            return {**head, "outside": {}, "status": FAIL, "reason": "no query stated"}
        outside = {}
        for key, rng in ranges.items():
            try:
                lo, hi = (None, None) if isinstance(rng, (str, bytes, bytearray, Mapping, Set)) else rng
            except (TypeError, ValueError):
                lo = hi = None
            v = query.get(key)
            if not (_named(key) and _finite(lo) and _finite(hi) and lo <= hi):
                outside[str(key)] = {"value": _num(v), "trained": _as_record(rng),
                                     "reason": "training range is not two finite bounds, min <= max"}
            elif not _finite(v) or not lo <= v <= hi:
                outside[str(key)] = {"value": _num(v), "trained": [float(lo), float(hi)]}
        for key in query:
            if key not in ranges:
                outside[str(key)] = {"value": _num(query[key]), "trained": None}
        status = PASS if not outside else FAIL
        return {**head, "outside": outside, "status": status,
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
    """Surrogate or table value against the strong baseline: the full solver at the same point.

    :func:`gate` passes the solver value from the case's own grid record; called
    directly, the caller is responsible for that match.
    """
    out = {"value": _num(value), "baseline": _num(solver_value), "baseline_kind": _num(baseline_kind),
           "tolerance_pct": _num(tolerance_pct)}
    if not isinstance(baseline_kind, str) or baseline_kind != STRONG_BASELINE:
        return {**out, "status": FAIL, "reason": f"weak baseline {baseline_kind!r}; need the {STRONG_BASELINE}"}
    if not (_finite(tolerance_pct) and tolerance_pct >= 0):
        return {**out, "status": FAIL, "reason": f"tolerance_pct must be finite and >= 0; got {tolerance_pct!r}"}
    if not (_finite(value) and _finite(solver_value) and solver_value != 0):
        return {**out, "status": FAIL, "reason": "value or baseline missing, not finite or zero"}
    err = _percent(value, solver_value)
    if not math.isfinite(err):
        return {**out, "status": FAIL, "reason": "baseline error is not finite"}
    status = PASS if abs(err) <= float(tolerance_pct) else FAIL
    return {**out, "error_pct": err, "status": status,
            "reason": f"{err:.3g} % from the solver at the same point (limit {tolerance_pct} %)"}


# --------------------------------------------------------------------------- the gate

def _balance_runs(case_type: str, runs: Sequence[Mapping]) -> list[dict]:
    recs, seen = [], {}
    if not isinstance(runs, Iterable) or isinstance(runs, (str, bytes, Mapping)):
        return []
    for r in runs:
        r = r if isinstance(r, Mapping) else {}
        name = _num(r.get("name"))  # a str subclass becomes a plain str, so names compare by value
        rec = {"name": name, **balance_check(case_type, r.get("inflow"), r.get("outflow"), r.get("recorded_pct"))}
        if not _named(name):
            rec.update(status=FAIL, reason="run has no name, so no mesh can be linked to it")
        else:
            seen[name] = seen.get(name, 0) + 1
        recs.append(rec)
    for rec in recs:
        if seen.get(rec["name"] if isinstance(rec["name"], str) else None, 0) > 1:
            rec.update(status=FAIL, reason=f"run name {rec['name']!r} is used by {seen[rec['name']]} runs")
    return recs


def _link_runs(link, passing: set) -> str | None:
    """Why the meshes of a grid study are not each linked to their own passing run, or None."""
    if hasattr(link, "tolist") and not isinstance(link, (str, bytes)):
        link = link.tolist()  # a NumPy array of names
    if link is None or isinstance(link, (str, bytes)) or not isinstance(link, Sequence) or len(link) != 3:
        return "the grid study does not name one run per mesh (grid 'runs': [fine, medium, coarse])"
    # Names first, then distinctness by value: a str subclass (np.str_) equals the plain name but may print
    # differently, so counting representations let two meshes share one run.
    for level, name in zip(LEVELS, link):
        if not _named(name):
            return f"the {level} mesh names no run (got {name!r}); each mesh names its run as a string"
    names = [str(n) for n in link]
    if len(set(names)) != 3:
        return f"the three meshes must link to three distinct runs; got {names}"
    for level, name in zip(LEVELS, names):
        if name not in passing:
            return f"no run named {name!r} with a passing balance for the {level} mesh"
    return None


def gate(case_id: str, case_type: str, runs: Sequence[Mapping], grid: Mapping | None = None,
         validation: Mapping | None = None, surrogate: Mapping | None = None,
         formal_order: float = 2.0, point: Mapping | None = None, diagnostics: Sequence[str] = ()) -> dict:
    """Run the four checks on one case and return its gate record.

    ``runs``: one mapping per run with a unique ``name``, ``inflow``, ``outflow`` and,
    when the record states one, ``recorded_pct``.
    ``grid``: ``{quantity: {"h": [fine, medium, coarse], "f": [...], "runs": [fine run,
    medium run, coarse run]}}``; each mesh names its own run, which must pass check 1.
    ``validation``: ``{quantity: {"D", "u_input", "u_D", "reference_kind", optional
    "S", "k" (minimum and default 2), "required_abs", "basis"}}``. S is the fine-grid value of the same quantity,
    the value u_num belongs to; an explicit S that differs from it fails.
    ``diagnostics``: grid quantities reported but excluded from the verdict; every
    other grid quantity must have a validation entry.
    ``surrogate``: ``{"guard": RangeGuard, "query", "value", "quantity",
    "baseline_kind", "tolerance_pct"}``, or None when the case uses no surrogate or
    table. The solver value is the fine-grid value of ``quantity`` in this case's
    grid record; an optional ``solver_value`` must agree with it.
    ``point``: the inputs the case's solver ran at; the surrogate query must be this point.
    """
    checks, reasons = {}, []
    if not _named(case_id):
        reasons.append("case_id must be a nonempty name")
    if isinstance(diagnostics, str):
        diagnostics = (diagnostics,)
    if not isinstance(diagnostics, Sequence) or not all(_named(q) for q in diagnostics):
        reasons.append("diagnostics must be a sequence of quantity names")
        diagnostics = ()

    bal_runs = _balance_runs(case_type, runs)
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
    passing = {r["name"] for r in bal_runs if r["status"] == PASS}

    diag: list[str] = []
    if not balance_ok:
        checks["grid"] = {"status": WITHHELD, "reason": "a run failed the balance"}
    elif not isinstance(grid, Mapping) or not grid or not all(map(_named, grid)):
        checks["grid"] = {"status": FAIL, "reason": "no three-mesh grid study stated"}
    else:
        per = {}
        for q, v in grid.items():
            v = v if isinstance(v, Mapping) else {}
            rec = grid_check(v.get("h"), v.get("f"), formal_order=formal_order)
            rec["runs"] = _as_record(v.get("runs"))
            if rec["status"] == PASS:
                why = _link_runs(v.get("runs"), passing)
                if why:
                    rec.update(status=FAIL, reason=why)
            per[q] = rec
        diag = [q for q in diagnostics if q in per]
        bad = [q for q, v in per.items() if v["status"] != PASS and q not in diag]
        checks["grid"] = {"status": FAIL if bad else PASS, "quantities": per, "diagnostics": diag,
                          "reason": ("GCI not established for " + ", ".join(bad)) if bad
                          else "GCI and observed order stated for every quantity"}

    if not balance_ok:
        checks["validation"] = {"status": WITHHELD, "reason": "a run failed the balance"}
    elif not isinstance(validation, Mapping) or not validation or not all(map(_named, validation)):
        checks["validation"] = {"status": FAIL, "reason": "no validation quantity stated"}
    else:
        gq = checks["grid"].get("quantities", {})
        per = {}
        for q, v in validation.items():
            v = v if isinstance(v, Mapping) else {}
            g = gq.get(q, {})
            u_num = g.get("u_num") if g.get("status") == PASS else None
            gf = g.get("f")
            fine = float(gf[0]) if isinstance(gf, list) and len(gf) == 3 and _finite(gf[0]) else None
            if q in diag:
                per[q] = {"basis": v.get("basis"), "status": FAIL,
                          "reason": f"{q} is named a diagnostic, so it cannot also be compared"}
                continue
            if "S" in v and u_num is not None and not _same(v["S"], fine):
                per[q] = {"basis": v.get("basis"), "S": _num(v["S"]), "fine_grid_value": fine, "status": FAIL,
                          "reason": f"S = {v['S']!r} is not the fine-grid value {fine:.6g} that u_num belongs to; "
                                    f"S and u_num must come from the same grid study"}
                continue
            S = fine if fine is not None else v.get("S")
            per[q] = {"basis": v.get("basis"),
                      **validation_check(S, v.get("D"), u_num, v.get("u_input"), v.get("u_D"),
                                         k=v.get("k", MIN_COVERAGE_FACTOR), required_abs=v.get("required_abs"),
                                         reference_kind=v.get("reference_kind"))}
        missing = [q for q in gq if q not in validation and q not in diag]
        states = {v["status"] for v in per.values()}
        # A case is validated against experiments or verified against benchmarks, never a mixture: either verdict
        # alone would misstate the other quantities' evidence.
        mixed = PASS in states and VERIFIED in states
        status = (FAIL if FAIL in states or missing or mixed else WITHHELD if WITHHELD in states
                  else VERIFIED if VERIFIED in states else PASS)
        names = {s: ", ".join(str(q) for q, v in per.items() if v["status"] == s)
                 for s in (FAIL, WITHHELD, VERIFIED, PASS)}
        if status == FAIL:
            parts = ([f"comparison fails for {names[FAIL]}"] if names[FAIL] else []) + (
                [f"no comparison stated for grid quantity {', '.join(map(str, missing))} (name it in diagnostics to "
                 f"exclude it from the verdict)"] if missing else []) + (
                [f"mixed references: experiment for {names[PASS]}, numerical benchmark for {names[VERIFIED]}; "
                 f"a case is validated against experiments only or verified against numerical benchmarks only"]
                if mixed else [])
            reason = "; ".join(parts)
        elif status == WITHHELD:
            reason = f"comparison withheld: no u_num for {names[WITHHELD]}"
        elif status == VERIFIED:
            reason = (f"compared with numerical benchmarks only ({names[VERIFIED]}): verification, not a physical "
                      f"validation; no experimental evidence")
        else:
            reason = "E and u_val stated against experiment for every quantity"
        checks["validation"] = {"status": status, "quantities": per, "reason": reason}

    if surrogate is None:
        checks["range_guard"] = {"status": NA, "reason": "the case uses no surrogate or lookup table"}
    else:
        eligible = {q: rec for q, rec in checks["grid"].get("quantities", {}).items() if q not in diag}
        checks["range_guard"] = _surrogate_check(surrogate, eligible, point)

    for name in ("balance", "grid", "validation", "range_guard"):
        if checks[name]["status"] in (FAIL, WITHHELD):
            reasons.append(f"{name}: {checks[name]['reason']}")
    validated = not reasons and checks["validation"]["status"] == PASS
    verdict = "rejected" if reasons else "accepted" if validated else "verified"
    return {"case": _num(case_id), "case_type": _num(case_type), "verdict": verdict, "validated": validated,
            "reasons": reasons, "checks": checks}


def _surrogate_check(surrogate: Mapping, grid_quantities: Mapping, point: Mapping | None) -> dict:
    guard = surrogate.get("guard") if isinstance(surrogate, Mapping) else None
    if not isinstance(guard, RangeGuard):
        return {"status": FAIL, "reason": "surrogate states no RangeGuard"}
    raw_query = surrogate.get("query")
    rg = guard.check(raw_query)
    query, point = _as_point(raw_query), _as_point(point)
    # With no query, no point or no trained input, a range or point check passes vacuously ({} == {}), so the
    # match between the table and the solver cannot be established and the comparison is withheld.
    unmatched = ("the surrogate states no query" if not query
                 else "the guard states no trained input" if not (isinstance(guard.ranges, Mapping) and guard.ranges)
                 else None)
    q = _num(surrogate.get("quantity"))
    rec = grid_quantities.get(q) if isinstance(q, str) else None
    head = {"quantity": q, "query": query, "point": point,
            "value": _num(surrogate.get("value")), "baseline_kind": _num(surrogate.get("baseline_kind")),
            "tolerance_pct": _num(surrogate.get("tolerance_pct"))}
    if unmatched:
        base = {**head, "status": WITHHELD, "reason": f"{unmatched}, so the table cannot be matched to the solver "
                                                      f"point; the comparison is withheld"}
    elif rg["status"] != PASS:
        base = {**head, "status": WITHHELD, "reason": "the query failed the training range check"}
    elif rec is None or rec.get("status") != PASS:
        base = {**head, "status": WITHHELD,
                "reason": f"no passing solver result for quantity {q!r} in this case's grid record; "
                          f"the comparison is withheld"}
    elif not point:
        base = {**head, "status": WITHHELD,
                "reason": "the case does not state the point its solver ran at; the comparison is withheld"}
    elif not _same_point(query, point):
        base = {**head, "status": FAIL, "reason": f"the table was queried at {query}, but the solver ran at {point}"}
    else:
        solver = rec["f"][0]
        sv = surrogate.get("solver_value")
        if "solver_value" in surrogate and not _same(sv, solver):
            base = {**head, "baseline": solver, "status": FAIL,
                    "reason": f"solver_value {sv!r} contradicts the solver record of {q} ({solver:.6g})"}
        else:
            base = {"quantity": q, "query": query, "point": point,
                    **baseline_check(surrogate.get("value"), solver, surrogate.get("tolerance_pct"),
                                     surrogate.get("baseline_kind"))}
    if unmatched:
        status = WITHHELD
    elif rg["status"] != PASS or base["status"] == FAIL:
        status = FAIL
    elif base["status"] == WITHHELD:
        status = WITHHELD
    else:
        status = PASS
    return {"status": status, "range": rg, "baseline": base, "reason": f"{rg['reason']}; {base['reason']}"}

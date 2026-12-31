"""Twin comparison report for one named subpart, tolerances fixed before the run.

The reference column is the licensed FE result. Each twin column (for example
CalculiX, PyNite or a closed form) is compared with it check by check. Every
check names, per twin column, one of the fixed tolerance classes below; there
is no free numeric tolerance. ``TwinPlan.fingerprint`` is recorded when the
plan is declared, and ``compare_twins`` refuses a plan whose fingerprint differs,
so a tolerance cannot be edited after the results are seen.

Relative difference = abs(twin - reference) / abs(reference). Row statuses:

- ``MISS``: relative difference > the class tolerance. A miss is a finding and
  carries its explanation, or ``"unexplained"``.
- ``AGREE``: within tolerance and <= 1 % (``AGREEMENT``). The 1 % band never
  widens a tighter class: a 0.5 % reaction-sum difference is a miss.
- ``WITHIN TOLERANCE``: within the class tolerance but above 1 %.
- ``NOT COMPARED``: the reference or twin value is absent or None, or the
  reference is zero (relative difference undefined). Never a pass.

Report status: FAIL with any miss, else NOT COMPARED with any row not
compared, else PASS. These are arithmetic agreement checks between solvers,
not design criteria or a compliance claim.
"""

import hashlib
import json
from collections.abc import Mapping
from dataclasses import dataclass, field
from math import isfinite
from numbers import Real

from digitalmodel.common._screening import at_limit, decimal_fraction

# Source: project acceptance criteria of issue #6800 (owner-set; no standard).
TOLERANCES = {
    "reaction_sum": 0.001,  # reaction sums
    "displacement": 0.02,  # same mesh and element order
    "far_field_stress": 0.02,  # same mesh and element order
    "linearised_stress": 0.03,  # membrane and bending stress on a path
    "buckling_factor": 0.05,  # first buckling factor
    "closed_form_beam_shell": 0.05,  # closed form vs FE nominal, beam/shell theory holds
    "closed_form_plate_patch": 0.10,  # closed form vs FE, plate panel under patch load
}
AGREEMENT = 0.01


def _text(value: object, label: str) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{label} must be a nonempty string")
    return value


def _value(value: object, label: str) -> float | None:
    """Return a finite float, None for a missing value; refuse anything else."""
    if value is None:
        return None
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{label} must be a finite real number or None, got {value!r}")
    number = float(value)
    if not isfinite(number):
        raise ValueError(f"{label} must be finite, got {value!r}")
    return number


@dataclass(frozen=True)
class TwinCheck:
    """One compared quantity: name, unit and tolerance class per twin column."""

    name: str
    unit: str
    tolerances: Mapping[str, str]

    def __post_init__(self) -> None:
        _text(self.name, "check name")
        _text(self.unit, "unit")
        if not isinstance(self.tolerances, Mapping) or not self.tolerances:
            raise ValueError("a check needs at least one twin column")
        for column, cls in self.tolerances.items():
            _text(column, "twin column")
            if not isinstance(cls, str) or cls not in TOLERANCES:
                raise ValueError(
                    f"unknown tolerance class {cls!r}; use one of {sorted(TOLERANCES)}"
                )
        object.__setattr__(self, "tolerances", dict(self.tolerances))


@dataclass(frozen=True)
class TwinPlan:
    """Checks for a named subpart, declared before any solver run."""

    subpart: str
    checks: tuple[TwinCheck, ...]

    def __post_init__(self) -> None:
        _text(self.subpart, "subpart")
        try:
            checks = tuple(self.checks)
        except TypeError as exc:
            raise ValueError("checks must be an iterable of TwinCheck") from exc
        if not checks or not all(isinstance(c, TwinCheck) for c in checks):
            raise ValueError("a plan needs at least one TwinCheck")
        if len({c.name for c in checks}) != len(checks):
            raise ValueError("duplicate check name")
        object.__setattr__(self, "checks", checks)

    @property
    def fingerprint(self) -> str:
        """SHA-256 of the declared checks and the tolerance values they resolve to."""
        payload = {
            "subpart": self.subpart,
            "checks": [
                [
                    c.name,
                    c.unit,
                    sorted((k, v, TOLERANCES[v]) for k, v in c.tolerances.items()),
                ]
                for c in self.checks
            ],
        }
        return hashlib.sha256(json.dumps(payload, sort_keys=True).encode()).hexdigest()


@dataclass(frozen=True)
class TwinRow:
    """One check against one twin column."""

    check: str
    column: str
    unit: str
    tolerance_class: str
    tolerance: float
    reference: float | None
    twin: float | None
    relative_difference: float | None
    status: str
    finding: str | None = None


@dataclass(frozen=True)
class TwinReport:
    """Rows for every declared (check, column) pair and the plan fingerprint."""

    subpart: str
    fingerprint: str
    rows: tuple[TwinRow, ...] = field(default_factory=tuple)

    @property
    def findings(self) -> tuple[tuple[str, str, str], ...]:
        """(check, column, explanation) for every miss."""
        return tuple(
            (r.check, r.column, r.finding) for r in self.rows if r.status == "MISS"
        )

    @property
    def status(self) -> str:
        """FAIL with any miss, NOT COMPARED with any gap, else PASS."""
        statuses = {r.status for r in self.rows}
        if "MISS" in statuses:
            return "FAIL"
        if "NOT COMPARED" in statuses or not self.rows:
            return "NOT COMPARED"
        return "PASS"


def compare_twins(
    plan: TwinPlan,
    declared_fingerprint: str,
    reference: Mapping[str, object],
    twins: Mapping[str, Mapping[str, object]],
    explanations: Mapping[tuple[str, str], str] | None = None,
) -> TwinReport:
    """Compare twin columns with the reference under the plan declared before the run.

    Args:
        plan: The declared checks.
        declared_fingerprint: ``plan.fingerprint`` as recorded before the run.
        reference: Check name -> licensed FE value (absent or None: not compared).
        twins: Twin column -> check name -> value (absent or None: not compared).
        explanations: (check, column) -> explanation for a miss.

    Raises:
        ValueError: on a changed plan, an undeclared column or check, or a
            value that is NaN, infinite, boolean or not a real number.
    """
    if not isinstance(plan, TwinPlan):
        raise ValueError("plan must be a TwinPlan")
    if declared_fingerprint != plan.fingerprint:
        raise ValueError(
            "plan fingerprint differs from the one declared before the run"
        )
    declared = {(c.name, col) for c in plan.checks for col in c.tolerances}
    names = {c.name for c in plan.checks}
    if not isinstance(reference, Mapping) or not isinstance(twins, Mapping):
        raise ValueError("reference and twins must be mappings")
    for name in reference:
        if name not in names:
            raise ValueError(f"reference check {name!r} not declared in the plan")
    for column, values in twins.items():
        if not isinstance(values, Mapping):
            raise ValueError(f"twin column {column!r} must map check names to values")
        for name in values:
            if (name, column) not in declared:
                raise ValueError(f"({name!r}, {column!r}) not declared in the plan")
    if explanations is not None and not isinstance(explanations, Mapping):
        raise ValueError("explanations must be a mapping")
    explanations = explanations or {}
    rows = []
    for check in plan.checks:
        ref = _value(reference.get(check.name), f"reference {check.name}")
        for column, cls in check.tolerances.items():
            twin = _value(
                twins.get(column, {}).get(check.name), f"{column} {check.name}"
            )
            tol = TOLERANCES[cls]
            rel, status, finding = None, "NOT COMPARED", None
            if ref is not None and twin is not None and ref != 0.0:
                # Compare the reported decimals without widening either limit.
                base = decimal_fraction(ref)
                difference = abs((decimal_fraction(twin) - base) / base)
                rel = at_limit(difference, tol, AGREEMENT)
                if rel > tol:
                    status = "MISS"
                    finding = explanations.get((check.name, column)) or "unexplained"
                else:
                    status = "AGREE" if rel <= AGREEMENT else "WITHIN TOLERANCE"
            rows.append(
                TwinRow(
                    check.name,
                    column,
                    check.unit,
                    cls,
                    tol,
                    ref,
                    twin,
                    rel,
                    status,
                    finding,
                )
            )
    return TwinReport(plan.subpart, plan.fingerprint, tuple(rows))

"""Convergence guard for an OpenFOAM grid/time-step triplet (#5769).

Decides whether a refined triplet may be reported with a grid convergence
index (GCI) and which GCI governs. Moved from the pilot
``scripts/oss_pilots/openfoam_pygcs_crosscheck.py``. Checks, per triplet:

1. the time-step refinement ratio matches the mesh ratio within 2 % when
   the study states that space and time were refined together. The test is
   the shared ``relative_error`` operator of
   :mod:`digitalmodel.infrastructure.analysis_criteria` (NIST DLMF 1.2.8,
   eq. 3.1.9), ``|r_dt - r_h| / |r_h|`` with the mesh ratio as reference,
   comparator ``<=`` (inclusive), limit ``DT_RATIO_TOL`` = 0.02, in exact
   arithmetic on the shortest decimal text of each ratio (#8982). The
   record of the worst pair is returned as ``dt_ratio_criterion``. Before
   #8982 the denominator was ``max(|r_h|, |r_dt|)``; a time-step ratio
   above the mesh ratio now gives a slightly larger metric (for r_h = 2 and
   r_dt = 2.0404, 0.0202 instead of 0.0198, so FAIL instead of PASS);
2. every run's maximum Courant number is at most the stated limit;
3. oscillatory triplets get no order-based GCI (verdict NOT_ESTABLISHED);
4. when pyGCS 1.1.1 is installed, the repository GCI
   (:func:`digitalmodel.verification.grid_convergence`) and pyGCS agree to
   1e-6 relative on order, extrapolated value and both GCIs; otherwise the
   verdict is NOT_ESTABLISHED;
5. the governing fine-grid GCI is the order-capped one: with pyGCS, its
   Oberkampf and Roy option (order clipped to [0.5, formal], safety factor 3
   when the observed order departs from the formal order by more than 10 %);
   without pyGCS, the order is capped at the formal order with safety
   factor 1.25 (as in ``docs/domains/cfd/runs/common/study.py``);
6. an observed order more than 10 % from the formal order is reported as
   not shown to be in the asymptotic range.

pyGCS (https://github.com/tomrobin-teschner/pyGCS, MIT) is optional and a
comparator only; the repository code stays authoritative. Version 1.1.1 has
two known defects: its fixed-point stopping test has no absolute value
(early stop on unequal ratios) and it maps the sign of a negative e32/e21 to
0 (Celik et al. 2008 use -1). Other versions are not used.

Verdicts: PASS, FAIL or NOT_ESTABLISHED, with the findings that set them.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from decimal import Decimal
from typing import Any

from digitalmodel.infrastructure.analysis_criteria import Criterion, CriterionResult, Quantity
from digitalmodel.verification import FS_THREE_MESH, GridConvergenceError, grid_convergence

__all__ = [
    "AGREEMENT_REL", "DT_RATIO_CRITERION", "DT_RATIO_TOL", "ORDER_DEPARTURE", "PYGCS_VERSION", "Triplet",
    "dt_ratio_check", "guard", "pygcs_available", "pygcs_gci", "repository_gci",
]

AGREEMENT_REL = 1e-6  # implementations of the same equations must agree to round-off
DT_RATIO_TOL = 0.02  # space and time refined together: ratios within 2 %
DT_RATIO_CRITERION = Criterion(
    "relative_error", "<=", "1", Quantity("0.02", "1"),
    "repository choice (#5769): time-step refinement ratio within 2 % of the mesh "
    "refinement ratio when space and time are refined together; not from a standard",
)
ORDER_DEPARTURE = 0.10  # Oberkampf and Roy (2010) Table 8.1 band, as coded in pyGCS 1.1.1
PYGCS_VERSION = "1.1.1"


@dataclass(frozen=True)
class Triplet:
    """Three settled values, ordered fine, medium, coarse."""

    name: str
    h: tuple[float, float, float]
    f: tuple[float, float, float]
    cells: tuple[int, int, int] | None = None
    dimension: int = 3
    formal_order: float = 2.0
    dt: tuple[float, float, float] | None = None
    max_courant: tuple[float, float, float] | None = None
    courant_limit: float | None = None
    published: dict[str, float] = field(default_factory=dict)

    def __post_init__(self) -> None:
        if not (math.isfinite(self.formal_order) and self.formal_order > 0):
            raise ValueError(f"formal_order must be finite and > 0, got {self.formal_order}")
        for name in ("dt", "max_courant"):
            values = getattr(self, name)
            if values is not None and (len(values) != 3 or not all(
                    math.isfinite(v) and v > 0 for v in values)):
                raise ValueError(f"{name} must be three finite positive values, got {values}")
        if (self.max_courant is None) != (self.courant_limit is None):
            raise ValueError("max_courant and courant_limit must be given together")


def repository_gci(t: Triplet) -> dict[str, Any]:
    """Repository three-grid GCI for ``t``; status monotone, oscillatory or NOT_ESTABLISHED."""
    try:
        r = grid_convergence(t.h, t.f)
    except GridConvergenceError as exc:
        return {"status": "NOT_ESTABLISHED", "reason": str(exc)}
    return {
        "status": "oscillatory" if r.oscillatory else "monotone",
        "p": r.p,
        "f_ext": r.f_ext,
        "gci_fine_pct": r.gci_fine_pct,
        "gci_medium_pct": r.gci_medium_pct,
    }


def pygcs_available() -> bool:
    """True when pyGCS at ``PYGCS_VERSION`` is importable."""
    try:
        from importlib.metadata import PackageNotFoundError, version

        return version("pyGCS") == PYGCS_VERSION
    except PackageNotFoundError:
        return False


def pygcs_gci(t: Triplet, *, oberkampf: bool = False) -> dict[str, Any]:
    """pyGCS on the same triplet. Raises ImportError when pyGCS is absent."""
    from pyGCS import GCI

    cells = list(t.cells) if t.cells else [3, 2, 1]  # only the sort order uses them
    g = GCI(dimension=t.dimension, simulation_order=t.formal_order, oberkampf_correction=oberkampf,
            cells=cells, grid_size=list(t.h), solution=list(t.f))
    return {
        "p": g.get("apparent_order"),
        "f_ext": g.get("extrapolated_value"),
        "gci_fine_pct": 100 * g.get("gci")[0],
        "gci_medium_pct": 100 * g.get("gci")[1],
        "safety_factor": g.get("safety_factor"),
    }


def _rel(a: float, b: float) -> float:
    return abs(a - b) / max(abs(a), abs(b), 1e-300)


def _ratio(value: float) -> Quantity:
    """A refinement ratio (unit 1) at the shortest decimal text of its float."""
    return Quantity(Decimal(repr(float(value))), "1")


def dt_ratio_check(h: tuple[float, float, float],
                   dt: tuple[float, float, float]) -> CriterionResult:
    """Worst ``relative_error`` of the time-step ratios against the mesh ratios (#8982).

    Each pair is ``DT_RATIO_CRITERION.evaluate(r_dt, r_h)``; the result with the
    largest metric is returned (the first one on a tie).
    """
    checks = [
        DT_RATIO_CRITERION.evaluate(_ratio(dt[i + 1] / dt[i]), _ratio(h[i + 1] / h[i]))
        for i in range(2)
    ]
    return max(checks, key=lambda c: c.metric)


def guard(t: Triplet, target_gci_pct: float | None = None, *,
          use_pygcs: bool | None = None) -> dict[str, Any]:
    """Convergence guard for one triplet. Verdict PASS, FAIL or NOT_ESTABLISHED.

    ``use_pygcs`` None uses pyGCS when :func:`pygcs_available`; False never does.
    """
    findings: list[str] = []
    verdict = "PASS"
    mine = repository_gci(t)
    result: dict[str, Any] = {"case": t.name, "ours": mine}

    if t.dt is not None:
        check = dt_ratio_check(t.h, t.dt)
        worst = float(check.metric)
        result["dt_ratio_mismatch"] = worst
        result["dt_ratio_criterion"] = check.to_record()
        if check.status == "FAIL":
            verdict = "FAIL"
            findings.append(f"time-step ratio differs from mesh ratio by {100 * worst:.1f} % "
                            f"(> {100 * DT_RATIO_TOL:.0f} %)")
    if t.max_courant is not None and t.courant_limit is not None:
        result["max_courant"] = max(t.max_courant)
        if max(t.max_courant) > t.courant_limit:
            verdict = "FAIL"
            findings.append(f"max Courant {max(t.max_courant):.3f} > limit {t.courant_limit}")

    if mine["status"] == "NOT_ESTABLISHED":
        result.update(verdict="NOT_ESTABLISHED" if verdict == "PASS" else verdict,
                      findings=findings + [mine["reason"]])
        return result
    if mine["status"] == "oscillatory":
        findings.append(
            "oscillatory triplet: no order-based GCI is claimed; the ITTC half-range bound applies. "
            "pyGCS 1.1.1 maps sign(e32/e21) < 0 to 0, which differs from Celik et al. when r21 != r32"
        )
        result.update(verdict="NOT_ESTABLISHED" if verdict == "PASS" else verdict, findings=findings)
        return result
    if not math.isfinite(mine["gci_fine_pct"]):
        # The relative error ea = |(f1 - f2)/f1| divides by f1 and is undefined for f1 = 0
        # (#5967), so GCI_fine = 1.25 ea / (r21^p - 1) (Celik et al. 2008, Eqs. 5 and 7) is
        # too; the order-capped and pyGCS GCIs divide by f1 as well. It meets no target.
        findings.append(f"fine-grid GCI is not finite (fine value {t.f[0]!r}): "
                        "the relative GCI is undefined, no target can be met")
        result.update(verdict="NOT_ESTABLISHED" if verdict == "PASS" else verdict, findings=findings)
        return result

    if use_pygcs is None:
        use_pygcs = pygcs_available()
    if use_pygcs:
        theirs = pygcs_gci(t)
        capped = pygcs_gci(t, oberkampf=True)
        result["pygcs"] = theirs
        result["pygcs_order_capped"] = capped
        diff = {k: _rel(mine[k], theirs[k]) for k in ("p", "f_ext", "gci_fine_pct", "gci_medium_pct")}
        result["relative_difference"] = diff
        if max(diff.values()) > AGREEMENT_REL and verdict == "PASS":
            verdict = "NOT_ESTABLISHED"
        if max(diff.values()) > AGREEMENT_REL:
            findings.append(f"implementations disagree (max relative difference {max(diff.values()):.2e})")
        governing = capped["gci_fine_pct"]
        result["governing_basis"] = "pyGCS order-capped (Oberkampf and Roy)"
    else:
        result["pygcs"] = "not used"
        governing = mine["gci_fine_pct"]
        result["governing_basis"] = "repository GCI"
        if mine["p"] > t.formal_order:
            r21 = t.h[1] / t.h[0]
            governing = (100 * FS_THREE_MESH * abs(t.f[1] - t.f[0]) / abs(t.f[0])
                         / (r21 ** t.formal_order - 1))
            result["governing_basis"] = f"repository GCI, order capped at {t.formal_order:g}, Fs 1.25"

    if abs(mine["p"] - t.formal_order) / t.formal_order > ORDER_DEPARTURE:
        findings.append(
            f"observed order {mine['p']:.2f} departs from formal order {t.formal_order:g} by more than "
            f"{100 * ORDER_DEPARTURE:.0f} %: triplet not shown to be in the asymptotic range"
        )
    result["governing_gci_fine_pct"] = governing
    if not math.isfinite(governing):
        findings.append("governing fine-grid GCI is not finite: no target can be met")
        result.update(verdict="NOT_ESTABLISHED" if verdict == "PASS" else verdict, findings=findings)
        return result
    if target_gci_pct is not None and governing > target_gci_pct and verdict == "PASS":
        verdict = "FAIL"
        findings.append(f"governing fine-grid GCI {governing:.3f} % > target {target_gci_pct} %")
    result.update(verdict=verdict, findings=findings)
    return result

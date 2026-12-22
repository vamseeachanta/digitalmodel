"""Pilot: cross-check the repository's grid-convergence index against pyGCS.

Optional OSS pilot for docs/oss-landscape/openfoam-frontier.md. pyGCS
(https://github.com/tomrobin-teschner/pyGCS, MIT, PyPI ``pyGCS``) is an
independent implementation of the Celik et al. (2008) three-grid procedure.
It is NOT a dependency of digitalmodel. Install it in a scratch environment::

    uv pip install pyGCS==1.1.1

The pilot adds an automatic convergence guard around finished OpenFOAM
triplets (mesh and time step refined together):

1. the repository GCI (``digitalmodel.verification.grid_convergence``) and
   pyGCS must agree on the observed order, extrapolated value and fine-grid
   GCI; disagreement means one implementation is outside its valid range;
2. the observed order is compared with the scheme's formal order; above it,
   the guard reports the order-capped GCI (Oberkampf and Roy correction in
   pyGCS: order clipped to [0.5, formal], safety factor 3 when the observed
   order departs from the formal order by more than 10 %);
3. oscillatory triplets get no order-based GCI: pyGCS maps the sign of
   e32/e21 to 0 for negative ratios, so its result there is not the Celik
   oscillatory estimate and the guard refuses it;
4. the time-step refinement ratio must match the mesh ratio within 2 % when
   the study claims space and time were refined together;
5. the maximum Courant number of every run must not exceed the stated limit.

Run ``python scripts/oss_pilots/openfoam_pygcs_crosscheck.py`` from the
repository root. Without pyGCS the script reports the repository values only
and exits 0.
"""

from __future__ import annotations

import argparse
import json
import math
import sys
import time
from dataclasses import asdict, dataclass, field
from pathlib import Path
from typing import Any, Sequence

from digitalmodel.verification import GridConvergenceError, grid_convergence

ROOT = Path(__file__).resolve().parents[2]
VS01_RESULTS = ROOT / "docs/domains/cfd/runs/vs-01-cylinder-re100/results/results.json"

AGREEMENT_REL = 1e-6  # implementations of the same equations must agree to round-off
DT_RATIO_TOL = 0.02  # space and time refined together: ratios within 2 %
ORDER_DEPARTURE = 0.10  # Oberkampf and Roy (2010) Table 8.1 band, as coded in pyGCS 1.1.1


def pygcs_available() -> bool:
    try:
        import pyGCS  # noqa: F401
    except ImportError:
        return False
    return True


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


def ours(t: Triplet) -> dict[str, Any]:
    start = time.perf_counter()
    try:
        r = grid_convergence(t.h, t.f)
    except GridConvergenceError as exc:
        return {"status": "NOT_ESTABLISHED", "reason": str(exc)}
    elapsed = time.perf_counter() - start
    return {
        "status": "oscillatory" if r.oscillatory else "monotone",
        "p": r.p,
        "f_ext": r.f_ext,
        "gci_fine_pct": r.gci_fine_pct,
        "gci_medium_pct": r.gci_medium_pct,
        "seconds": elapsed,
    }


def pygcs(t: Triplet, *, oberkampf: bool = False) -> dict[str, Any]:
    """pyGCS 1.1.1 on the same triplet. Raises ImportError when absent."""
    from pyGCS import GCI

    cells = list(t.cells) if t.cells else [1, 2, 3]  # only the sort order uses them
    start = time.perf_counter()
    g = GCI(
        dimension=t.dimension,
        simulation_order=t.formal_order,
        oberkampf_correction=oberkampf,
        cells=cells,
        grid_size=list(t.h),
        solution=list(t.f),
    )
    p = g.get("apparent_order")
    out = {
        "p": p,
        "f_ext": g.get("extrapolated_value"),
        "gci_fine_pct": 100 * g.get("gci")[0],
        "gci_medium_pct": 100 * g.get("gci")[1],
        "safety_factor": g.get("safety_factor"),
        "seconds": time.perf_counter() - start,
    }
    return out


def _rel(a: float, b: float) -> float:
    return abs(a - b) / max(abs(a), abs(b), 1e-300)


def guard(t: Triplet, target_gci_pct: float | None = None) -> dict[str, Any]:
    """Convergence guard for one triplet. Verdict PASS, FAIL or NOT_ESTABLISHED."""
    findings: list[str] = []
    verdict = "PASS"
    mine = ours(t)
    result: dict[str, Any] = {"case": t.name, "ours": mine}

    if t.dt is not None:
        r_h = (t.h[1] / t.h[0], t.h[2] / t.h[1])
        r_dt = (t.dt[1] / t.dt[0], t.dt[2] / t.dt[1])
        worst = max(_rel(a, b) for a, b in zip(r_h, r_dt))
        result["dt_ratio_mismatch"] = worst
        if worst > DT_RATIO_TOL:
            verdict = "FAIL"
            findings.append(f"time-step ratio differs from mesh ratio by {100 * worst:.1f} % (> {100 * DT_RATIO_TOL:.0f} %)")
    if t.max_courant is not None and t.courant_limit is not None:
        result["max_courant"] = max(t.max_courant)
        if max(t.max_courant) > t.courant_limit:
            verdict = "FAIL"
            findings.append(f"max Courant {max(t.max_courant):.3f} > limit {t.courant_limit}")

    if mine["status"] == "NOT_ESTABLISHED":
        result.update(verdict="NOT_ESTABLISHED", findings=findings + [mine["reason"]])
        return result
    if mine["status"] == "oscillatory":
        findings.append(
            "oscillatory triplet: no order-based GCI is claimed; the ITTC half-range bound applies. "
            "pyGCS 1.1.1 maps sign(e32/e21) < 0 to 0, which differs from Celik et al. when r21 != r32"
        )
        result.update(verdict="NOT_ESTABLISHED" if verdict == "PASS" else verdict, findings=findings)
        return result

    if pygcs_available():
        theirs = pygcs(t)
        capped = pygcs(t, oberkampf=True)
        result["pygcs"] = theirs
        result["pygcs_order_capped"] = capped
        diff = {k: _rel(mine[k], theirs[k]) for k in ("p", "f_ext", "gci_fine_pct", "gci_medium_pct")}
        result["relative_difference"] = diff
        if max(diff.values()) > AGREEMENT_REL:
            verdict = "NOT_ESTABLISHED"
            findings.append(f"implementations disagree (max relative difference {max(diff.values()):.2e})")
        governing = capped["gci_fine_pct"]
    else:
        result["pygcs"] = "not installed"
        governing = mine["gci_fine_pct"]
        if mine["p"] > t.formal_order:
            # same cap as docs/domains/cfd/runs/common/study.py, safety factor 1.25
            r21 = t.h[1] / t.h[0]
            governing = 100 * 1.25 * abs(t.f[1] - t.f[0]) / abs(t.f[0]) / (r21 ** t.formal_order - 1)

    if abs(mine["p"] - t.formal_order) / t.formal_order > ORDER_DEPARTURE:
        findings.append(
            f"observed order {mine['p']:.2f} departs from formal order {t.formal_order:g} by more than "
            f"{100 * ORDER_DEPARTURE:.0f} %: triplet not shown to be in the asymptotic range"
        )
    result["governing_gci_fine_pct"] = governing
    if target_gci_pct is not None and governing > target_gci_pct and verdict == "PASS":
        verdict = "FAIL"
        findings.append(f"governing fine-grid GCI {governing:.3f} % > target {target_gci_pct} %")
    result.update(verdict=verdict, findings=findings)
    return result


def nasa_example() -> Triplet:
    """NASA NPARC 'Examining Spatial (Grid) Convergence', example study.

    Published p = 1.786170, extrapolated 0.97130, GCI fine 0.103083 %,
    GCI medium 0.356249 % (also pinned in tests/solvers/openfoam/test_resistance_campaign.py).
    """
    return Triplet(
        name="NPARC example (h = 1, 2, 4)",
        h=(1.0, 2.0, 4.0),
        f=(0.97050, 0.96854, 0.96178),
        cells=(4, 2, 1),
        formal_order=2.0,
        published={"p": 1.786170, "f_ext": 0.97130, "gci_fine_pct": 0.103083, "gci_medium_pct": 0.356249},
    )


def unequal_ratio_example() -> Triplet:
    """Manufactured f = 1 + 0.2 h**1.7 on h = 1, 1.5, 3 (r21 = 1.5, r32 = 2).

    Exact: p = 1.7, f_ext = 1. pyGCS 1.1.1 stops its fixed-point iteration
    when the residual changes sign (no absolute value in its stopping test),
    so the guard is expected to report the disagreement.
    """
    h = (1.0, 1.5, 3.0)
    return Triplet(
        name="Manufactured, unequal ratios (p = 1.7)",
        h=h, f=tuple(1.0 + 0.2 * x ** 1.7 for x in h), cells=(9, 4, 1), formal_order=2.0,
        published={"p": 1.7, "f_ext": 1.0},
    )


def vs01_triplets(path: Path = VS01_RESULTS) -> list[Triplet]:
    """VS-01 laminar cylinder, Re 100: 2-D triplet, space and time refined by 1.5."""
    runs = json.loads(path.read_text(encoding="utf-8"))["runs"]
    order = [runs["fine"], runs["medium"], runs["coarse"]]
    cells = tuple(int(r["cells"]) for r in order)
    h = tuple((1.0 / c) ** 0.5 for c in cells)  # 2-D: one cell through the span
    out = []
    for key, label in (("Cd_mean", "mean Cd"), ("Cl_rms", "Cl' (rms)"), ("St", "St"),
                       ("Cd_half_range", "Cd half range")):
        out.append(Triplet(
            name=f"VS-01 {label}",
            h=h, f=tuple(float(r[key]) for r in order), cells=cells, dimension=2,
            formal_order=2.0, dt=tuple(float(r["dt"]) for r in order),
            max_courant=tuple(float(r["max_courant"]) for r in order), courant_limit=1.0,
        ))
    return out


def _fmt(x: Any, nd: int = 6) -> str:
    return f"{x:.{nd}f}" if isinstance(x, float) and math.isfinite(x) else str(x)


def markdown(results: Sequence[dict[str, Any]]) -> str:
    lines = [
        "| Case | p ours | p pyGCS | f_ext ours | f_ext pyGCS | GCI fine % ours | GCI fine % pyGCS | Governing GCI % (order-capped) | Max rel. diff | Verdict |",
        "|---|---:|---:|---:|---:|---:|---:|---:|---:|---|",
    ]
    for r in results:
        o, t = r["ours"], r.get("pygcs")
        t = t if isinstance(t, dict) else {}
        diff = r.get("relative_difference")
        lines.append("| " + " | ".join([
            r["case"], _fmt(o.get("p"), 4), _fmt(t.get("p"), 4), _fmt(o.get("f_ext")), _fmt(t.get("f_ext")),
            _fmt(o.get("gci_fine_pct"), 4), _fmt(t.get("gci_fine_pct"), 4),
            _fmt(r.get("governing_gci_fine_pct"), 4),
            f"{max(diff.values()):.1e}" if diff else "-", r["verdict"],
        ]) + " |")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--json", type=Path, help="write the full results to this file")
    ap.add_argument("--target-gci", type=float, default=None, help="fine-grid GCI target in percent")
    args = ap.parse_args(argv)
    triplets = [nasa_example(), unequal_ratio_example(), *vs01_triplets()]
    results = [guard(t, args.target_gci) for t in triplets]
    print(f"pyGCS installed: {pygcs_available()}")
    print(markdown(results))
    for r in results:
        for finding in r["findings"]:
            print(f"- {r['case']}: {finding}")
    if args.json:
        args.json.write_text(json.dumps(results, indent=1, default=str), encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())

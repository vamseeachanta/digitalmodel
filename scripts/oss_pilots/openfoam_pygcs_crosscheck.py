"""Pilot: cross-check the repository's grid-convergence index against pyGCS.

Optional OSS pilot for docs/oss-landscape/openfoam-frontier.md. pyGCS
(https://github.com/tomrobin-teschner/pyGCS, MIT, PyPI ``pyGCS``) is an
independent implementation of the Celik et al. (2008) three-grid procedure.
It is NOT a dependency of digitalmodel. Install it in a scratch environment::

    uv pip install pyGCS==1.1.1

The guard itself is ``digitalmodel.solvers.openfoam.convergence_guard``
(#5769); this script runs it on the example triplets. It adds an automatic
convergence guard around finished OpenFOAM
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
from pathlib import Path
from typing import Any, Sequence

from digitalmodel.solvers.openfoam.convergence_guard import (  # noqa: F401  (re-exported)
    AGREEMENT_REL,
    DT_RATIO_TOL,
    ORDER_DEPARTURE,
    Triplet,
    guard,
    pygcs_available,
    pygcs_gci,
    repository_gci,
)

ROOT = Path(__file__).resolve().parents[2]
VS01_RESULTS = ROOT / "docs/domains/cfd/runs/vs-01-cylinder-re100/results/results.json"

# The guard lives in src/digitalmodel/solvers/openfoam/convergence_guard.py (#5769).
ours = repository_gci
pygcs = pygcs_gci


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

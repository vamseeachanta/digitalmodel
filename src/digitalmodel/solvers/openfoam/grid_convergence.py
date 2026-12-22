"""Grid convergence of a resistance coefficient from a systematic mesh triplet.

Implements the ASME V&V 20 / Roache grid convergence index (GCI) for three
meshes of representative cell size ``h1 < h2 < h3`` (fine, medium, coarse)
with refinement ratios ``r21 = h2/h1`` and ``r32 = h3/h2``, and the
Richardson-extrapolated value the sequence tends to. The observed order of
accuracy ``p`` is solved from the three values (iteratively when the ratios
are unequal), the extrapolated value from the fine pair, and the GCI on the
fine mesh with a factor of safety of 1.25 (three-mesh study).

Inputs are the settled coefficient per mesh, e.g. the mean of the final
window of ``forceCoeffs`` output, read with :func:`settled_mean`. The
representative size is the finest in-plane cell the builder records in
``case_provenance.json`` (``mesh.free_surface.in_plane_cell_size_m``), which
is what the wave resolution is set by; for a uniform refinement the ratio of
those is the ratio of every cell.

The 1 % target the calm-water resistance programme accepts is a GCI on the MEDIUM mesh (the
one the production setting corresponds to), so :func:`gci_report` returns
both the fine-mesh GCI (the usual number) and the medium-mesh GCI.
"""

from __future__ import annotations

import json
from pathlib import Path
from typing import Sequence

from digitalmodel.verification import (
    FS_THREE_MESH,
    GridConvergence,
    GridConvergenceError,
    grid_convergence,
)

__all__ = [
    "FS_THREE_MESH", "GridConvergence", "grid_convergence", "settled_mean",
    "gci_report", "GridConvergenceError",
]


def settled_mean(coefficient_dat: Path, column: str = "Cd", window: int = 400) -> tuple[float, float, int]:
    """Mean and drift of the last ``window`` rows of a forceCoeffs ``coefficient.dat``.

    Returns (mean over the last window, two-window drift in %, rows). The
    drift is |mean(last window) - mean(previous window)| / mean(last window):
    the settling check the free-surface gate applies (0.2 % per component).
    """
    lines = [line for line in Path(coefficient_dat).read_text(encoding="utf-8").splitlines() if line.strip()]
    header = [line for line in lines if line.startswith("#") and column in line]
    if not header:
        raise GridConvergenceError(f"{coefficient_dat}: no header naming column {column!r}")
    names = header[-1].lstrip("#").split()
    col = names.index(column)
    rows = [line.split() for line in lines if not line.startswith("#")]
    if len(rows) < 2 * window:
        raise GridConvergenceError(f"{coefficient_dat}: {len(rows)} rows, need {2 * window} for two windows")
    vals = [float(r[col]) for r in rows]
    last = sum(vals[-window:]) / window
    prev = sum(vals[-2 * window:-window]) / window
    drift = abs(last - prev) / abs(last) * 100 if last else float("nan")
    return last, drift, len(rows)


def gci_report(cases: Sequence[Path], column: str = "Cd", window: int = 400,
               coeff_relpath: str = "postProcessing/forceCoeffs/0/coefficient.dat",
               *, near_wall_measurements=None, near_wall_criteria=None,
               formal_order: float = 2.0, target_gci_pct: float | None = None) -> dict:
    """Assemble a triplet report from three case directories (any order).

    Reads each case's in-plane cell from ``case_provenance.json`` and the
    settled coefficient from its forceCoeffs output; sorts fine -> coarse.
    ``guard`` holds the convergence-guard verdict (#5769): the governing,
    order-capped fine-grid GCI against ``formal_order`` and, when given,
    ``target_gci_pct``.
    """
    from .convergence_guard import Triplet, guard
    from .near_wall_acceptance import assess_near_wall

    names = [Path(case).name for case in cases]
    if len(set(names)) != len(names):
        raise GridConvergenceError("near-wall case identities must be unique")
    supplied = near_wall_measurements or {}
    wall = assess_near_wall({name: supplied.get(name) for name in names}, near_wall_criteria)
    if not wall["passed"]:
        raise GridConvergenceError(f"near-wall qualification {wall['status']}: {wall}")
    rows = []
    for case in cases:
        case = Path(case)
        prov = json.loads((case / "case_provenance.json").read_text())
        h = prov["mesh"]["free_surface"]["in_plane_cell_size_m"]
        cells = prov["mesh"].get("estimated_cells")
        mean, drift, n = settled_mean(case / coeff_relpath, column=column, window=window)
        rows.append(dict(case=case.name, h_m=h, cells_est=cells, value=mean, drift_pct=drift, rows=n,
                         cells_per_wavelength=prov["mesh"]["free_surface"].get("cells_per_wavelength")))
    rows.sort(key=lambda r: r["h_m"])
    gc = grid_convergence([r["h_m"] for r in rows], [r["value"] for r in rows])
    triplet = Triplet(name=column, h=tuple(r["h_m"] for r in rows), f=tuple(r["value"] for r in rows),
                      formal_order=formal_order)
    return {"column": column, "window": window, "meshes": rows, "gci": gc.to_dict(), "near_wall": wall,
            "guard": guard(triplet, target_gci_pct)}


# --------------------------------------------------------------------------- #
#  CLI: triplet report on Cd and on its pressure / viscous parts
# --------------------------------------------------------------------------- #

def force_split(case: Path, window: int = 400, forces_relpath: str = "postProcessing/forces/0/force.dat") -> tuple[float, float]:
    """(pressure share, viscous share) of the x-force over the last window, from
    a `forces` function object's force.dat (total_x, pressure_x, viscous_x)."""
    rows = [
        line.split()
        for line in (Path(case) / forces_relpath).read_text(encoding="utf-8").splitlines()
        if line.strip() and not line.startswith("#")
    ]
    if len(rows) < window:
        raise GridConvergenceError(f"{case}: {len(rows)} force rows, need {window}")
    last = rows[-window:]
    tot = sum(float(r[1]) for r in last) / window
    pr = sum(float(r[4]) for r in last) / window
    vi = sum(float(r[7]) for r in last) / window
    return pr / tot, vi / tot


def main(argv: list[str] | None = None) -> int:
    import argparse

    ap = argparse.ArgumentParser(description="three-mesh Richardson / GCI on Cd and its pressure and viscous parts")
    ap.add_argument("cases", nargs=3, type=Path)
    ap.add_argument("--window", type=int, default=400)
    ap.add_argument("--json", type=Path, default=None, help="write the full report here")
    ap.add_argument("--near-wall", type=Path, required=True,
                    help="JSON with criteria and per-case measured wall evidence")
    ns = ap.parse_args(argv)
    from .near_wall_acceptance import NearWallCriteria, WallMeasurement

    evidence = json.loads(ns.near_wall.read_text(encoding="utf-8"))
    criteria = NearWallCriteria(**evidence["criteria"])
    measurements = {name: WallMeasurement(**value)
                    for name, value in evidence["measurements"].items()}
    rep = gci_report(ns.cases, column="Cd", window=ns.window,
                     near_wall_criteria=criteria, near_wall_measurements=measurements)
    meshes = rep["meshes"]
    for m in meshes:
        pr, vi = force_split(next(c for c in ns.cases if c.name == m["case"]), ns.window)
        m["Cp"], m["Cf"] = m["value"] * pr, m["value"] * vi
    parts = {"Cd": [m["value"] for m in meshes], "Cp": [m["Cp"] for m in meshes], "Cf": [m["Cf"] for m in meshes]}
    h = [m["h_m"] for m in meshes]
    rep["parts"] = {}
    print(f"{'case':16s} {'cells/λ':>8s} {'h [m]':>9s} {'Cd':>11s} {'Cp':>11s} {'Cf':>11s} {'drift%':>7s}")
    for m in meshes:
        print(f"{m['case']:16s} {m['cells_per_wavelength']:8.1f} {m['h_m']:9.5f} {m['value']:11.4e} {m['Cp']:11.4e} {m['Cf']:11.4e} {m['drift_pct']:7.3f}")
    print(f"\n{'quantity':9s} {'p':>6s} {'extrap':>11s} {'GCI fine%':>10s} {'GCI med%':>9s} {'e21%':>7s} {'e32%':>7s} {'asym':>6s} {'conv':>11s}")
    for k, f in parts.items():
        try:
            g = grid_convergence(h, f)
            rep["parts"][k] = g.to_dict()
            print(f"{k:9s} {g.p:6.2f} {g.f_ext:11.4e} {g.gci_fine_pct:10.3f} {g.gci_medium_pct:9.3f} {g.e21_pct:7.3f} {g.e32_pct:7.3f} {g.asymptotic_ratio:6.2f} {'oscillatory' if g.oscillatory else 'monotone':>11s}")
        except GridConvergenceError as exc:
            rep["parts"][k] = {"error": str(exc)}
            print(f"{k:9s} -- {exc}")
    if ns.json:
        ns.json.write_text(json.dumps(rep, indent=2) + "\n")
    return 0


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())

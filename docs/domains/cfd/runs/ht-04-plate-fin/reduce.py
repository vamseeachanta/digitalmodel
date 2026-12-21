"""Reduce HT-04 runs: thermal resistance and its parts, heat balance, y+, grid uncertainty.

Usage: python reduce.py <runs folder> <output folder>
"""

from __future__ import annotations

import csv
import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
sys.path.insert(0, str(HERE.parents[0] / "common"))
import make_case as mc  # noqa: E402
import ofcase as of  # noqa: E402
import study  # noqa: E402

# Ventola Table 3: the paper's own resistance model (K/W)
PAPER = {"5.6": dict(base=0.017 + 0.133, fins=0.553), "8.8": dict(base=0.017 + 0.133, fins=0.450),
         "11.5": dict(base=0.017 + 0.133, fins=0.400)}


def monitor(case, rel):
    return np.array(of.table(sorted((case / "postProcessing").glob(rel))[-1]))


def station_heat(case, power, t_in):
    """Heat carried by the air at each station along the duct, as a share of the power.

    Cell-centre sum of rho U cp (T - T_in) over each column of the block mesh: good to
    about 2 %, enough to tell an unsettled duct from an error at the heat sink.
    """
    ranks = len(list(case.glob("processor*")))
    last = max((float(d.name), d.name) for d in (case / "processor0").iterdir() if of._isnum(d.name))[1]
    src = [case / f"processor{i}" / last / "air" for i in range(ranks)]
    if not (src[0] / "C").exists():
        of.foam(f"mpirun --bind-to none -np {ranks} postProcess -func writeCellCentres -region air -latestTime -parallel",
                case, "log.centres.air")
    c, u, t, rho = (np.vstack([of._internal(d / f) for d in src]) for f in ("C", "U", "T", "rho"))
    area = np.ones(len(c))
    for axis in (1, 2):                                # cell widths from the centres, first face at zero
        centres, idx = np.unique(np.round(c[:, axis], 8), return_inverse=True)
        faces = [0.0]
        for v in centres:
            faces.append(2 * v - faces[-1])
        area *= np.diff(faces)[idx]
    x, ix = np.unique(np.round(c[:, 0], 8), return_inverse=True)
    q = np.bincount(ix, 2 * rho[:, 0] * u[:, 0] * mc.CP * (t[:, 0] - t_in) * area) / power
    return x, q


def reduce_case(case):
    s = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    m = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    src, wet = monitor(case, "sink/source/*/surfaceFieldValue.dat"), monitor(case, "sink/wetted/*/surfaceFieldValue.dat")
    smax = monitor(case, "sink/sourceMax/*/surfaceFieldValue.dat")[-1, 1]
    p, t_in = s["power_W"], s["T_in_C"] + 273.15
    force = monitor(case, "air/forces/*/force.dat")
    t_out, mdot = monitor(case, "air/tOut/*/surfaceFieldValue.dat")[-1, 1], monitor(case, "air/mOut/*/surfaceFieldValue.dat")[-1, 1]
    q = {}
    f = sorted((case / "postProcessing").glob("air/q_air/*/wallHeatFlux.dat"))[-1]
    for line in f.read_text(encoding="utf-8").splitlines():
        if not line.startswith("#"):
            w = line.split()
            q[w[1]] = float(w[4])
    yp = {}
    for line in sorted((case / "postProcessing").glob("air/yPlus/*/yPlus.dat"))[-1].read_text(encoding="utf-8").splitlines():
        if not line.startswith("#"):
            w = line.split()
            yp[w[1]] = dict(min=float(w[2]), max=float(w[3]), mean=float(w[4]))
    x, carried = station_heat(case, p, t_in)
    behind = (x > mc.L) & (x < mc.L + 0.010)               # first 10 mm behind the heat sink
    n = min(11, len(src) - 1)                          # last 100 iterations
    rb, rf = (src[-1, 1] - wet[-1, 1]) / p, (wet[-1, 1] - t_in) / p
    r = mc.R_JC + rb + rf
    win = src[-n:, 1]
    area = mc.W * mc.L + 2 * mc.NF * mc.H * (mc.L + mc.TF)        # base top plus fin flanks and ends (paper, Eq. 12)
    fx = force[-n:, 1]
    dyn = 0.5 * mc.RHO * s["u_in"] ** 2 * (mc.W * mc.H) / 2
    return dict(
        run=case.name, speed=s["speed"], grid=s["grid"], refinement=s["refinement"], model=s["model"],
        cells=m["cells_total"], iterations=m["steps"], wall_s=m["wall_s"]["solver"], partition_md5=m["partition_md5"],
        u_in=s["u_in"], power_W=p, R_ja=float(r), R_ja_measured=s["R_ja_measured"],
        error_pct=float(100 * (r / s["R_ja_measured"] - 1)), R_jc=mc.R_JC, R_base=float(rb), R_fins=float(rf),
        R_base_paper=PAPER[s["speed"]]["base"], R_fins_paper=PAPER[s["speed"]]["fins"],
        error_without_R_jc_pct=float(100 * ((rb + rf) / (s["R_ja_measured"] - mc.R_JC) - 1)),
        T_source_K=float(src[-1, 1]), T_source_max_K=float(smax), T_fins_K=float(wet[-1, 1]),
        h_mean_W_m2K=float(p / (area * (wet[-1, 1] - t_in))),
        heat_to_air_W=float(2 * q["air_to_sink"]), heat_carried_W=float(2 * mdot * mc.CP * (t_out - t_in)),
        heat_wall_error_pct=float(100 * (2 * q["air_to_sink"] / p - 1)),
        heat_balance_pct=float(100 * (2 * mdot * mc.CP * (t_out - t_in) / p - 1)),
        heat_behind_sink_pct=float(100 * (carried[behind].mean() - 1)),
        Cd=float(fx.mean() / dyn), Cd_pressure=float(force[-n:, 4].mean() / dyn), Cd_friction=float(force[-n:, 7].mean() / dyn),
        Cd_swing_pct=float(100 * np.ptp(fx) / abs(fx.mean())), R_swing_pct=float(100 * np.ptp(win) / p / r),
        y_plus=yp)


def main(runs, out):
    runs, out = Path(runs), Path(out)
    out.mkdir(parents=True, exist_ok=True)
    rows = []
    for c in sorted(runs.glob("v*")):
        m = c / "manifest.json"
        if m.exists() and json.loads(m.read_text(encoding="utf-8"))["finished"]:
            rows.append(reduce_case(c))
    res = {"case": "HT-04", "runs": rows, "grid_uncertainty": {}}
    for v in mc.POINTS:
        trip = {r["grid"]: r for r in rows if r["run"] == f"v{v}_{r['grid']}"}
        if len(trip) == 3:
            h = [1 / mc.GRIDS[g] for g in mc.GRIDS]
            res["grid_uncertainty"][v] = {k: study.uncertainty(h, [trip[g][k] for g in mc.GRIDS])
                                          for k in ("R_ja", "R_base", "R_fins", "Cd", "Cd_pressure", "Cd_friction")}
    (out / "results.json").write_text(json.dumps(res, indent=1) + "\n", encoding="utf-8")
    keys = ["run", "cells", "R_ja", "R_ja_measured", "error_pct", "R_base", "R_fins", "Cd", "heat_balance_pct"]
    with open(out / "runs.csv", "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(keys)
        w.writerows([f"{r[k]:.5g}" if isinstance(r[k], float) else r[k] for k in keys] for r in rows)
    return res


if __name__ == "__main__":
    d = main(*sys.argv[1:3])
    for r in d["runs"]:
        print({k: (round(v, 4) if isinstance(v, float) else v) for k, v in r.items()})
    print(json.dumps(d["grid_uncertainty"]))

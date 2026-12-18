"""Reduce HT-02 runs: local and mean Nusselt number, heat flow through each surface, shedding.

Usage: python reduce.py <runs folder> <published data folder> <output folder>

The Nusselt number is q D / (k (T_wall - T_air)). ``k`` is taken at the film
temperature; the value at the wall temperature is reported as well.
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

D = 2 * mc.RO


def raw(case, name):
    return np.loadtxt(sorted((case / "postProcessing").glob(f"pipe/**/{name}_pipe.raw"))[-1])


def heat(case, region):
    """{patch: array of (time, heat in W)} from the wallHeatFlux monitor."""
    out = {}
    f = sorted((case / "postProcessing").glob(f"{region}/q_{region}/*/wallHeatFlux.dat"))[-1]
    for line in f.read_text(encoding="utf-8").splitlines():
        if not line.startswith("#"):
            w = line.split()
            out.setdefault(w[1], []).append((float(w[0]), float(w[4])))
    return {k: np.array(v) for k, v in out.items()}


def angle_mean(theta, nu):
    """Mean over 0 to 180 degrees (both halves already folded)."""
    t, n = np.r_[0, theta, 180], np.r_[nu[0], nu, nu[-1]]
    return float(np.sum((n[1:] + n[:-1]) / 2 * np.diff(t)) / 180)


def local_nu(case, mode):
    q, t = raw(case, "wallHeatFluxMean"), raw(case, "TMean")
    tw = float(t[:, 3].mean())
    k_film = mc.air_props((tw + mc.T_INF) / 2)[2]
    nu = q[:, 3] * D / (k_film * (t[:, 3] - mc.T_INF))
    th = np.degrees(np.arccos(np.clip(-q[:, 2] / np.hypot(q[:, 1], q[:, 2]), -1, 1)))
    halves = []
    for side in (q[:, 1] <= 1e-9, q[:, 1] >= -1e-9):     # fold left and right halves
        o = np.argsort(th[side])
        halves.append((th[side][o], nu[side][o]))
    u, left = halves[0]
    right = np.interp(u, *halves[1])
    return u, (left + right) / 2, float(np.max(np.abs(left - right))), tw, k_film


def reduce_case(case, ref):
    s = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    m = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    th, nu, asym, tw, k = local_nu(case, s["mode"])
    t0 = s["averaged_from"]
    flows = {}
    for r in mc.REGIONS:
        for p, a in heat(case, r).items():
            w = a[a[:, 0] >= t0]
            half = len(w) // 2
            flows[f"{r}:{p}"] = dict(mean_W=float(w[:, 1].mean()), first_half_W=float(w[:half, 1].mean()),
                                     second_half_W=float(w[half:, 1].mean()), swing_W=float(np.ptp(w[:, 1])))
    air, cu_o = flows["air:airToCopper"]["mean_W"], flows["copper:copperToAir"]["mean_W"]
    cu_i, wat = flows["copper:copperToWater"]["mean_W"], flows["water:waterToCopper"]["mean_W"]
    rho, mu, kf = mc.air_props((tw + mc.T_INF) / 2)
    dt = tw - mc.T_INF
    ref_nu = np.interp(ref[:, 0], th, nu)
    out = dict(
        run=case.name, mode=s["mode"], grid=s["grid"], refinement=s.get("refinement"), convection=s["convection"],
        cells=m["cells_total"], cells_around=s["cells_around"], steps=m["steps"], dt=s["dt"], end=s["end"],
        averaged_from=t0, wall_s=m["wall_s"]["solver"], partition_md5=m["partition_md5"], ranks=m["ranks"],
        Nu_mean=angle_mean(th, nu), Nu_mean_wall_k=angle_mean(th, nu) * k / mc.air_props(tw)[2],
        Nu_reference=angle_mean(ref[:, 0], ref[:, 1]),
        Nu_front=float(nu[0]), Nu_back=float(nu[-1]), Nu_min=float(nu.min()), theta_min=float(th[nu.argmin()]),
        left_right_max_difference=asym, T_wall_K=tw, heat=flows,
        mismatch_air_copper_pct=100 * abs(air + cu_o) / abs(air),
        mismatch_copper_water_pct=100 * abs(cu_i + wat) / abs(air),
        through_pipe_wall_pct=100 * abs(cu_o + cu_i) / abs(air),
        drift_pct=100 * abs(flows["air:airToCopper"]["second_half_W"] / flows["air:airToCopper"]["first_half_W"] - 1),
        rms_difference=float(np.sqrt(np.mean((ref_nu - ref[:, 1]) ** 2))))
    out["Nu_error_pct"] = 100 * (out["Nu_mean"] / out["Nu_reference"] - 1)
    if s["mode"] == "free":
        out["Ra_film"] = 9.81 / ((tw + mc.T_INF) / 2) * dt * D**3 / ((mu / rho) * (kf / (rho * 1000)))
    else:
        out["Re_film"], r_in = mc.U_AIR * D * rho / mu, mc.air_props(mc.T_INF)
        out["Re_inlet"] = mc.U_AIR * D * r_in[0] / r_in[1]
        f = np.array(of.table(sorted((case / "postProcessing").glob("air/forces/*/force.dat"))[-1]))
        f = f[f[:, 0] >= t0]
        y = f[:, 2] - f[:, 2].mean()
        up = np.where((y[:-1] < 0) & (y[1:] >= 0))[0]
        tz = f[up, 0] - y[up] * (f[up + 1, 0] - f[up, 0]) / (y[up + 1] - y[up])
        if len(tz) > 2:
            out["periods_in_average"], out["shedding_Hz"] = len(tz) - 1, float((len(tz) - 1) / (tz[-1] - tz[0]))
            out["Strouhal"] = out["shedding_Hz"] * D / mc.U_AIR
        q0 = 0.5 * r_in[0] * mc.U_AIR**2 * D * mc.LX
        out["Cd"], out["Cl_amplitude"] = float(f[:, 3].mean() / q0), float(np.ptp(f[:, 2]) / 2 / q0)
    return out, np.c_[th, nu]


def main(runs, published, outdir):
    runs, outdir = Path(runs), Path(outdir)
    outdir.mkdir(parents=True, exist_ok=True)
    res = {"case": "HT-02", "runs": [], "grid_uncertainty": {}}
    for mode, tag in (("free", "Free"), ("forced", "Forced")):
        base = Path(published) / f"{tag}ConvectionCHT/{tag}ConvectionCHT/results"
        ref = np.loadtxt(base / f"NuExp{tag}.dat")
        trip = {}
        for case in sorted(runs.glob(f"{mode}_*")):
            m = case / "manifest.json"
            if not m.exists() or not json.loads(m.read_text(encoding="utf-8"))["finished"]:
                continue
            r, prof = reduce_case(case, ref)
            res["runs"].append(r)
            if r["grid"] in mc.GRIDS and case.name == f"{mode}_{r['grid']}":
                trip[r["grid"]] = r
            with open(outdir / f"nu_{case.name}.csv", "w", newline="", encoding="utf-8") as f:
                w = csv.writer(f)
                w.writerow(["theta_deg", "Nu"])
                w.writerows([f"{a:.3f}", f"{b:.4f}"] for a, b in prof)
        if len(trip) == 3:
            h = [1 / mc.GRIDS[g] for g in mc.GRIDS]
            res["grid_uncertainty"][mode] = {k: study.uncertainty(h, [trip[g][k] for g in mc.GRIDS]) for k in
                                             ("Nu_mean", "Nu_front", "Nu_back", *(("Cd", "Strouhal") if mode == "forced" else ()))}
    (outdir / "results.json").write_text(json.dumps(res, indent=1) + "\n", encoding="utf-8")
    return res


if __name__ == "__main__":
    for r in main(*sys.argv[1:4])["runs"]:
        print({k: (round(v, 4) if isinstance(v, float) else v) for k, v in r.items() if k != "heat"})

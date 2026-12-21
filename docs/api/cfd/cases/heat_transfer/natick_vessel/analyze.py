"""Post-process the axisymmetric Natick vessel run: hull and wake temperature rise.

usage: python analyze.py <run_dir> <out_dir>
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))

from foamread import SEQ_CMAP, SERIES, TEXT2, latest_time, read_dat, read_internal, read_raw_surface  # noqa: E402

T_SW = 283.15


def main() -> None:
    run, out = Path(sys.argv[1]), Path(sys.argv[2])
    out.mkdir(parents=True, exist_ok=True)
    s = json.loads((run / "case_setup.json").read_text())
    q_flux = s["q_flux_w_m2"]
    hc = s["hand_calc"]
    tdir = latest_time(run)
    pp = run / "postProcessing"
    # transient run: average the monitors over the second half (the fieldAverage window)
    def window_mean(name):
        h = read_dat(next((pp / name).rglob("*.dat")))
        w = h[:, 0] >= h[-1, 0] / 2
        return float(h[w, 1].mean()) - T_SW, h

    t_avg, hist = window_mean("hullT")
    t_max, _ = window_mean("hullTmax")
    t_outlet, _ = window_mean("outletT")
    half = hist[hist[:, 0] >= hist[-1, 0] / 2]
    n = len(half) // 2
    tail = np.array([half[:n, 1].mean(), half[n:, 1].mean()])  # first and second quarter means
    h_cfd = q_flux / t_avg
    wake = {}
    for f in sorted((pp / "wake" / tdir.name).glob("*.csv")):
        d = np.genfromtxt(f, delimiter=",", names=True)
        r = d["y"]
        dT = (d["TMean"] if "TMean" in d.dtype.names else d["T"]) - T_SW
        name = f.stem.split("_T")[0]
        dist = float(name.split("x")[1].rstrip("m").split("_")[0])
        # area-weighted mean over r < 2 R and peak
        ux = d["UMean_0"] if "UMean_0" in d.dtype.names else (d["U_0"] if "U_0" in d.dtype.names else None)
        wake[dist] = {"r_m": r.tolist(), "dT_K": dT.tolist(), "peak_K": float(dT.max()),
                      "u_axis_m_s": float(ux[0]) if ux is not None else None}
    hull = None
    hp = sorted((pp / "hullProfile" / tdir.name).glob("TMean*")) or sorted((pp / "hullProfile" / tdir.name).glob("T_*"))
    for f in hp:
        if f.is_file():
            try:
                arr = read_raw_surface(f)
            except ValueError:
                continue
            if arr.ndim == 2 and arr.shape[1] >= 4:
                hull = arr
                break
    yplus = None
    yp = list((pp / "yPlus").rglob("*.dat"))
    if yp:
        txt = yp[0].read_text().splitlines()[-1].split()
        yplus = {"min": float(txt[2]), "max": float(txt[3]), "avg": float(txt[4])}
    res = {
        "openfoam_time_dir": tdir.name, "current_m_s": s["current_m_s"], "q_hull_w": s["q_hull_w"],
        "q_flux_w_m2": q_flux,
        "hull_rise_mean_K": {"cfd": t_avg, "hand": hc["hull_rise_mean_k"],
                             "diff_pct": (t_avg - hc["hull_rise_mean_k"]) / hc["hull_rise_mean_k"] * 100},
        "h_mean_w_m2k": {"cfd": h_cfd, "hand": hc["h_external_mean"],
                         "diff_pct": (h_cfd - hc["h_external_mean"]) / hc["h_external_mean"] * 100},
        "hull_rise_max_K": t_max,
        "hull_rise_change_between_window_halves_K": float(tail.max() - tail.min()),
        "averaging_window_s": [float(half[0, 0]), float(half[-1, 0])],
        "outlet_mixed_rise_K": t_outlet,
        "wake_peak_rise_K_by_distance_m": {k: v["peak_K"] for k, v in sorted(wake.items())},
        "y_plus_hull": yplus,
        "scaling_note": "linear in hull flux; multiply rises by (actual hull heat / q_hull_w)",
        "network": hc["network"],
    }
    share = hc["network"]["q_hull_w"] / s["q_hull_w"]
    res["realistic_hull_share"] = share
    res["realistic_scaled"] = {"hull_rise_mean_K": t_avg * share,
                               "wake_peak_rise_K_by_distance_m": {k: v["peak_K"] * share
                                                                  for k, v in sorted(wake.items())}}
    (out / "results.json").write_text(json.dumps(res, indent=2) + "\n")

    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    C = read_internal(tdir / "C")
    T = read_internal(tdir / ("TMean" if (tdir / "TMean").is_file() else "T")) - T_SW
    r = np.hypot(C[:, 1], C[:, 2])
    win = (C[:, 0] > -4) & (C[:, 0] < 40) & (r < 5)
    fig, axes = plt.subplots(2, 1, figsize=(12, 7.5), constrained_layout=True)
    ax = axes[0]
    vmax = float(np.percentile(T[win], 99.8))
    cf = ax.tricontourf(C[win, 0], r[win], T[win], levels=np.linspace(0, vmax, 16), cmap=SEQ_CMAP, extend="max")
    L, R, a = s["vessel"]["length"], s["vessel"]["diameter"] / 2, s["vessel"]["cap_length"]
    th = np.linspace(0, np.pi / 2, 40)
    xs = np.concatenate([a - a * np.cos(th), [L - a], L - a + a * np.sin(th)])
    rs = np.concatenate([R * np.sin(th), [R], R * np.cos(th)])
    ax.fill_between(xs, 0, rs, color="#d9d9d9", ec=TEXT2)
    ax.set_aspect("equal")
    ax.set_xlabel("x along the current (m), vessel nose at 0")
    ax.set_ylabel("r (m)")
    ax.set_title(f"Seawater temperature rise (K), {s['q_hull_w'] / 1e3:g} kW through the hull, "
                 f"{s['current_m_s']:g} m/s current (bounding case, time mean)", fontsize=10)
    fig.colorbar(cf, ax=ax, shrink=0.9, label="K")
    ax = axes[1]
    for i, (dist, w) in enumerate(sorted(wake.items())[:3]):
        ax.plot(w["dT_K"], w["r_m"], color=SERIES[i], lw=2, label=f"{dist:g} m behind the tail")
    ax.set_xlabel("Temperature rise (K), bounding case")
    ax.set_ylabel("r (m)")
    ax.legend(frameon=False, fontsize=8)
    ax.grid(alpha=0.3)
    fig.savefig(out / "natick_vessel.png", dpi=110)
    plt.close(fig)
    if hull is not None:
        np.savetxt(out / "hull_profile.csv", hull[np.argsort(hull[:, 0])][:, [0, 1, 2, 3]], delimiter=",",
                   fmt="%.5f", header="x_m,y_m,z_m,T_K", comments="")
    for dist, w in wake.items():
        np.savetxt(out / f"wake_{dist:g}m.csv", np.column_stack([w["r_m"], w["dT_K"]]), delimiter=",",
                   fmt="%.6f", header="r_m,dT_K", comments="")
    print(json.dumps({k: v for k, v in res.items() if k != "network"}, indent=1))


if __name__ == "__main__":
    main()

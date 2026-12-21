"""Post-process a data center pod run: server inlet temperatures, ASHRAE ranges, RCI and RTI.

Each rack intake face is split into N_SERVERS equal height bands; a band's mean
face temperature is that server's inlet temperature.

usage: python analyze.py <run_dir> <out_dir>
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))
sys.path.insert(0, str(HERE.parents[5] / "src"))

from foamread import SEQ_CMAP, TEXT2, latest_time, read_dat, read_internal, read_raw_surface  # noqa: E402

from digitalmodel.thermal.datacenter import (  # noqa: E402
    ASHRAE_A1_ALLOWABLE, ASHRAE_RECOMMENDED, classify, rci, rti)

N_SERVERS = 6


def main() -> None:
    run, out = Path(sys.argv[1]), Path(sys.argv[2])
    out.mkdir(parents=True, exist_ok=True)
    setup = json.loads((run / "case_setup.json").read_text())
    d = setup["design"]
    rh = setup["rack_size_m"][2]
    tdir = latest_time(run)
    surf = next((run / "postProcessing" / "intakes" / tdir.name).rglob("*_intakes*"))
    raw = read_raw_surface(surf)
    xyz, Tf = raw[:, :3], raw[:, 3] - 273.15
    inlets = {}
    for name, r in setup["racks"].items():
        x0, x1 = r["x"]
        sel = (np.abs(xyz[:, 1] - r["front_y"]) < 1e-3) & (xyz[:, 0] > x0) & (xyz[:, 0] < x1)
        z = xyz[sel, 2]
        t = Tf[sel]
        bands = []
        for b in range(N_SERVERS):
            m = (z >= b * rh / N_SERVERS) & (z < (b + 1) * rh / N_SERVERS)
            bands.append(float(t[m].mean()))
        inlets[name] = {"servers_bottom_to_top_C": bands, "max_face_C": float(t.max()),
                        "mean_C": float(t.mean())}
    allv = np.array([v for r in inlets.values() for v in r["servers_bottom_to_top_C"]])
    hi, lo = rci(allv)
    pp = run / "postProcessing"
    t_ret = read_dat(next((pp / "returnT").rglob("*.dat")))[-1, 1] - 273.15
    m_ret = read_dat(next((pp / "returnFlow").rglob("*.dat")))[-1, 1]
    rti_cfd = rti(t_ret, d["supply_c"], d["rack_dt_k"])
    classes = {}
    for v in allv:
        classes[classify(v)] = classes.get(classify(v), 0) + 1
    res = {
        "openfoam_time_dir": tdir.name,
        "design": d,
        "supply_velocity_m_s": setup["supply_velocity_m_s"],
        "server_inlet_C": {"mean": float(allv.mean()), "max": float(allv.max()), "min": float(allv.min()),
                           "max_face": max(r["max_face_C"] for r in inlets.values())},
        "servers_by_ashrae_class": classes,
        "n_servers": int(len(allv)),
        "rci_hi_pct": hi, "rci_lo_pct": lo,
        "return_C_cfd": t_ret, "return_C_hand": d["return_c_hand"],
        "return_mass_flow_kg_s": m_ret,
        "rti_cfd_pct": rti_cfd, "rti_hand_pct": d["rti_hand_pct"],
        "per_rack": inlets,
        "criteria": {"ashrae_recommended_C": ASHRAE_RECOMMENDED, "ashrae_A1_allowable_C": ASHRAE_A1_ALLOWABLE},
    }
    (out / "results.json").write_text(json.dumps(res, indent=2) + "\n")

    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    names = list(inlets)
    grid = np.array([inlets[n]["servers_bottom_to_top_C"] for n in names]).T
    fig, axes = plt.subplots(1, 2, figsize=(13, 4.6), constrained_layout=True,
                             gridspec_kw={"width_ratios": [1, 1.4]})
    ax = axes[0]
    im = ax.imshow(grid, origin="lower", cmap=SEQ_CMAP, aspect="auto",
                   vmin=d["supply_c"], vmax=max(ASHRAE_A1_ALLOWABLE[1], grid.max()))
    for i in range(grid.shape[0]):
        for j in range(grid.shape[1]):
            ax.text(j, i, f"{grid[i, j]:.1f}", ha="center", va="center", fontsize=7,
                    color="white" if grid[i, j] > 0.5 * (d["supply_c"] + 32) + 3 else "#191919")
    ax.set_xticks(range(len(names)), names)
    ax.set_yticks(range(N_SERVERS), [f"{(b + 0.5) * rh / N_SERVERS:.2f}" for b in range(N_SERVERS)])
    ax.set_xlabel("Rack")
    ax.set_ylabel("Server height (m)")
    ax.set_title(f"Server inlet temperature (C), {d['rack_kw']:g} kW/rack, "
                 f"air share {d['rack_air_kw']:g} kW", fontsize=10)
    fig.colorbar(im, ax=ax, shrink=0.85, label="C")

    C = read_internal(tdir / "C")
    T = read_internal(tdir / "T") - 273.15
    xs = 1.2 + 0.3 + 2 * 0.6  # mid-width of the middle rack pair (A3/B3)
    sel = np.abs(C[:, 0] - xs) < setup["cell_m"] / 2
    ax = axes[1]
    lv = np.linspace(d["supply_c"], max(d["supply_c"] + d["rack_dt_k"] + 2, float(T[sel].max())), 18)
    cf = ax.tricontourf(C[sel, 1], C[sel, 2], T[sel], levels=lv, cmap=SEQ_CMAP)
    cs = ax.tricontour(C[sel, 1], C[sel, 2], T[sel], levels=[ASHRAE_RECOMMENDED[1]], colors=TEXT2, linewidths=1)
    ax.clabel(cs, fmt="27 C", fontsize=8)
    for r in ("A3", "B3"):
        (lo_, hi_) = setup["racks"][r]["box"]
        ax.add_patch(plt.Rectangle((lo_[1], lo_[2]), hi_[1] - lo_[1], hi_[2] - lo_[2], fc="#d9d9d9", ec=TEXT2, zorder=3))
    ax.set_aspect("equal")
    ax.set_xlabel("y across the pod (m); cold aisle between the racks")
    ax.set_ylabel("z (m)")
    ax.set_title(f"Section through racks A3 and B3 (x = {xs:.2f} m)", fontsize=10)
    fig.colorbar(cf, ax=ax, shrink=0.85, label="Air temperature (C)")
    tag = f"{d['rack_kw']:g}kW_liq{d['liquid_fraction']:g}"
    fig.savefig(out / f"datacenter_{tag}.png", dpi=110)
    plt.close(fig)
    np.savetxt(out / f"server_inlets_{tag}.csv", grid, delimiter=",", fmt="%.2f",
               header=",".join(names), comments="")
    print(json.dumps({k: v for k, v in res.items() if k != "per_rack"}, indent=1))


if __name__ == "__main__":
    main()

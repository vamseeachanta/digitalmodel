"""Reduce the HT-06 runs to results.json and one figure.

    python reduce.py <runs folder>
    python reduce.py --rejudge          # recompute the verdict of the committed results.json

Run folders are named ``<res|por>_<grid>_q<flow>``. Values are means over the last
``WINDOW`` iterations; the swing is the range over that window. The grid
uncertainty is the three-grid GCI of ``digitalmodel.verification`` (Celik et al.
2008, unequal ratios 1.5 and 4/3), safety factor 1.25. The porous grids round their
y cells per segment (20, 29, 39 across the half plate), so their true ratios differ from
1.5 and 4/3 and their GCIs are indicative only; the verdict uses the resolved GCIs alone.
The verdict counts that uncertainty: see ``judge``.
"""

from __future__ import annotations

import json
import math
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[4] / "src"))
sys.path.insert(0, str(HERE))
import make_case as mc  # noqa: E402
from digitalmodel.verification import GridConvergenceError, grid_convergence  # noqa: E402

WINDOW = 200
GRIDS = ("coarse", "medium", "fine")
H = {"coarse": 1.0, "medium": 1 / 1.5, "fine": 0.5}          # cell size relative to the coarse grid
MODELS = {"res": "resolved", "por": "porous"}
T_IN = mc.CFG["inlet_c"] + 273.15
POWER = mc.CFG["power_w"]


def series(case, region, name):
    """Concatenate a monitor over every restart folder; return (iterations, values)."""
    rows = {}
    for f in sorted((case / "postProcessing" / region / name).glob("*/*.dat"), key=lambda p: float(p.parent.name)):
        for r in mc.of.table(f):
            rows[int(r[0])] = r[1]
    it = np.array(sorted(rows))
    return it, np.array([rows[i] for i in it])


def settled(case, region, name):
    it, v = series(case, region, name)
    if len(it) < WINDOW // 10:
        raise ValueError(f"{name} lacks a full {WINDOW}-iteration window")
    w = v[it > it[-1] - WINDOW]
    if len(w) < WINDOW // 10 or not np.isfinite(w).all():
        raise ValueError(f"{name} has missing or invalid monitor samples")
    return float(w.mean()), float(w.max() - w.min())


def y_edges(model, grid):
    mc.check_model(model)
    n = mc.CFG["grids"][grid]
    if model == "resolved":
        ys, kinds = mc.strips()
        counts = [(n["channel"] // 2) if j == 0 else n[k] for j, k in enumerate(kinds)]
    else:
        ys, cy = mc.porous_planes(grid)
        counts = [c for c, _ in cy]
    return np.concatenate([[0.0], *[np.linspace(a, b, c + 1)[1:] for a, b, c in zip(ys[:-1], ys[1:], counts)]])


def flow_split(case, model, grid):
    """Flow per channel at mid-length, as a fraction of the mean channel flow, against channel centre y (mm)."""
    raw = sorted((case / "postProcessing/split").glob("*/U_mid.raw"), key=lambda p: float(p.parent.name))[-1]
    d = np.loadtxt(raw, comments="#", ndmin=2)
    if d.shape[1] < 4 or not np.isfinite(d).all():
        raise ValueError("invalid mid-plane samples")
    d = d[d[:, 2] < mc.Z_FIN]
    edges = y_edges(model, grid)
    k = np.clip(np.searchsorted(edges, d[:, 1]) - 1, 0, len(edges) - 2)
    dz = mc.G["fin_height"] / mc.CFG["grids"][grid]["fin_height"]
    q = d[:, 3] * (edges[k + 1] - edges[k]) * dz
    total = q.sum()
    counts = mc.CFG["grids"][grid]
    ny = (mc.NPITCH - 0.5) * counts["channel"] if model == "resolved" else len(edges) - 1
    if len(d) != ny * counts["fin_height"] or not np.isfinite(total) or total <= 0:
        raise ValueError("incomplete mid-plane or invalid total flow")
    n_ch = mc.NPITCH - 0.5                                  # channels in the half plate
    mean = total / n_ch
    centres = np.arange(mc.NPITCH) * mc.P                   # channel k is centred on y = k pitch
    if model == "resolved":
        ch = np.rint(d[:, 1] / mc.P).astype(int)
        per = np.bincount(ch, weights=q, minlength=mc.NPITCH)
        per[0] *= 2                                          # the central channel is cut in half
        frac = per / mean
    else:
        width = np.bincount(k, weights=q, minlength=len(edges) - 1) / np.diff(edges)   # flow per unit width
        frac = np.interp(centres, 0.5 * (edges[1:] + edges[:-1]), width) * mc.P / mean
    bands = [(0.0, 4.75), (4.75, 9.75), (9.75, 14.75), (14.75, 20.0)]   # ten channels each; the first includes the half central one
    yc = centres / mc.MM
    weight = frac * np.where(np.arange(mc.NPITCH) == 0, 0.5, 1.0)   # half of the central channel is in the model
    band = [float(weight[(yc >= a) & (yc < b)].sum() / weight.sum()) for a, b in bands]
    return {"y_mm": (centres / mc.MM).round(3).tolist(), "fraction_of_mean": frac.round(4).tolist(),
            "max_over_mean": float(frac.max()), "min_over_mean": float(frac.min()),
            "band_mm": bands, "band_share": band, "flow_at_mid_length_kg_s_half": float(total * mc.W["rho"])}


def reduce_case(case):
    setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    man = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    v = {n: settled(case, r, n) for r, n in (("copper", "heater"), ("copper", "heaterMax"), ("water", "pIn"),
                                             ("water", "pOut"), ("water", "pUp"), ("water", "pDown"),
                                             ("water", "tOut"), ("water", "mOut"))}
    m = {k: x[0] for k, x in v.items()}
    r_mean = (m["heater"] - T_IN) / POWER
    dp = m["pIn"] - m["pOut"]
    carried = m["mOut"] * mc.W["cp"] * (m["tOut"] - T_IN)
    wall = {}
    for f in sorted((case / "postProcessing/water/q_water").glob("*/wallHeatFlux.dat"), key=lambda p: float(p.parent.name)):
        for line in f.read_text(encoding="utf-8").splitlines():
            if line.strip() and not line.startswith("#"):
                t, patch, *_, total = line.split()
                wall[patch] = float(total)
    return {"run": case.name, "model": setup["model"], "grid": setup["grid"], "flow_l_min": setup["flow_l_min"],
            "cells": man["cells_total"], "iterations": man["steps"], "finished": man["finished"],
            "solver_wall_s": man["wall_s"]["solver"], "us_per_cell_step": man["us_per_cell_step"],
            "partition_md5": man["partition_md5"], "openfoam_build": man.get("openfoam_build"),
            "start_from": man.get("start_from"),
            "r_heater_mean_k_w": r_mean, "r_heater_max_k_w": (m["heaterMax"] - T_IN) / POWER,
            "heater_mean_c": m["heater"] - 273.15, "heater_max_c": m["heaterMax"] - 273.15,
            "dp_ports_pa": dp, "dp_fin_block_pa": m["pUp"] - m["pDown"],
            "dp_manifolds_pa": dp - (m["pUp"] - m["pDown"]),
            "water_out_c": m["tOut"] - 273.15, "heat_balance_outlet_pct": 100 * (carried / (POWER / 2) - 1),
            "heat_through_wetted_walls_w_half": sum(wall.values()),
            "swing_pct": {"r_heater_mean": 100 * v["heater"][1] / (m["heater"] - T_IN),
                          "dp_ports": 100 * v["pIn"][1] / dp,
                          "water_out_rise": 100 * v["tOut"][1] / (m["tOut"] - T_IN)},
            "theory": {k: x for k, x in setup["theory"].items()
                       if setup["model"] == "porous" or k not in ("darcy_d_m2", "forchheimer_f_m", "area_density_m",
                                                                  "fin_kappa_w_mk")},
            "flow_split": flow_split(case, setup["model"], setup["grid"])}


def study(runs, model, flow, key):
    picked = [r for r in runs if r["model"] == model and mc.finite(r["flow_l_min"])
              and r["flow_l_min"] == flow and r.get("finished", True) is True]
    pick = {r["grid"]: r[key] for r in picked}
    if not mc.finite(flow) or flow <= 0 or len(picked) != len(pick):
        return None
    if not all(g in pick for g in GRIDS):
        return None
    return grid_metrics([pick[x] for x in GRIDS])


def grid_metrics(vals):
    """Compute the uncertainty from a complete coarse-to-fine triplet."""
    if not (isinstance(vals, (list, tuple)) and len(vals) == len(GRIDS)
            and all(mc.finite(v) and v > 0 for v in vals)):
        return None
    try:
        g = grid_convergence([H[x] for x in GRIDS[::-1]], vals[::-1])
    except GridConvergenceError as e:
        return {"state": f"no order: {e}", "values": vals,
                "half_range_pct": 50 * float(np.ptp(vals)) / abs(vals[-1])}
    return {"state": "oscillatory" if g.oscillatory else "monotonic", "order": g.p, "extrapolated": g.f_ext,
            "gci_fine_pct": g.gci_fine_pct, "values": vals,
            "asymptotic_ratio": g.asymptotic_ratio}


def finest(runs, model, flow):
    if not mc.finite(flow) or flow <= 0:
        return None
    for g in GRIDS[::-1]:
        matches = [r for r in runs if r["model"] == model and r["grid"] == g and r["finished"] is True
                   and mc.finite(r["flow_l_min"]) and r["flow_l_min"] == flow]
        if matches:
            return matches[0] if len(matches) == 1 else None
    return None


def uncertainty_pct(entry):
    """Grid uncertainty of the resolved reference: the fine-grid GCI, else the half-range across grids."""
    if not isinstance(entry, dict):
        return math.nan
    value = entry.get("gci_fine_pct", entry.get("half_range_pct"))
    return float(value) if mc.finite(value) else math.nan


def judge(compare, grid, flows, lim):
    """Verdict per criterion: True (pass), False (fail) or None (not established), with the reason.

    A flow passes when |error| + U <= lim and fails when |error| - U > lim, where U is the
    resolved reference's grid uncertainty at that flow. Anything else, a flow that was not
    compared, a NaN in the error, in U or in the reference's grid values, or a negative U,
    leaves the criterion not established.
    """
    by_flow = {}
    for c in compare:
        q = c.get("flow_l_min")
        if mc.finite(q) and q > 0:
            by_flow[q] = None if q in by_flow else c
    references = {}
    for name, ref in (grid.get("resolved") or {}).items():
        try:
            q = float(name) if isinstance(name, str) else name
        except ValueError:
            continue
        if mc.finite(q) and q > 0:
            references[q] = None if q in references else ref
    verdict, basis = {}, {}
    for k in ("r_heater_mean_k_w", "dp_ports_pa"):
        states = []
        for q in flows:
            c = by_flow.get(q) if mc.finite(q) else None
            if c is None or any(c.get(m + "_grid", "fine") != "fine" for m in MODELS.values()):
                states.append((None, f"{q} L/min not compared"))
                continue
            error = c.get(f"{k}_error_pct")
            entry = (references.get(q) or {}).get(k)
            u = uncertainty_pct(entry)
            vals = entry.get("values") if isinstance(entry, dict) else None
            metrics = grid_metrics(vals)
            if not (mc.finite(lim) and lim >= 0 and mc.finite(error) and math.isfinite(u) and metrics):
                states.append((None, f"{q} L/min: inputs incomplete, invalid or not finite"))
                continue
            if "resolved_grid" in c or "porous_grid" in c or f"{k}_resolved" in c or f"{k}_porous" in c:
                a, b = c.get(f"{k}_resolved"), c.get(f"{k}_porous")
                if not (mc.finite(a) and a == vals[-1] and mc.finite(b) and b > 0
                        and math.isclose(error, 100 * (b / a - 1), abs_tol=1e-12)
                        and math.isclose(u, uncertainty_pct(metrics), abs_tol=1e-12)):
                    states.append((None, f"{q} L/min: inconsistent comparison"))
                    continue
            e = abs(float(error))
            # A ratio such as 105 / 100 loses a few ulps when converted to percent.
            tolerance = 1e-13 if lim else 0.
            if u < 0:
                states.append((None, f"{q} L/min: grid uncertainty {u:.3f} is negative"))
            elif e + u <= lim + tolerance:
                states.append((True, f"{q} L/min: |{e:.3f}| + {u:.3f} <= {lim} %"))
            elif e - u > lim + tolerance:
                states.append((False, f"{q} L/min: |{e:.3f}| - {u:.3f} > {lim} %"))
            else:
                states.append((None, f"{q} L/min: |{e:.3f}| +/- {u:.3f} straddles {lim} %"))
        flags = [s for s, _ in states]
        if not flags:
            verdict[k] = None
        elif any(f is False for f in flags):
            verdict[k] = False
        elif all(f is True for f in flags):
            verdict[k] = True
        else:
            verdict[k] = None
        basis[k] = "; ".join(b for _, b in states) or "no flows"
    return verdict, basis


def rejudge(path=HERE / "results.json"):
    """Recompute the verdict of a committed results.json from its own comparison and grid study."""
    out = json.loads(Path(path).read_text(encoding="utf-8"))
    if out["pass_limit_pct"] != mc.CFG["pass"]["porous_against_resolved_pct"]:
        raise ValueError("pass_limit_pct differs from case.yaml")
    out["pass"], out["pass_basis"] = judge(out["porous_against_resolved"], out["grid_study"],
                                           mc.CFG["flows_l_min"], out["pass_limit_pct"])
    Path(path).write_text(json.dumps(out, indent=1) + "\n", encoding="utf-8")
    return out["pass"]


def main(root):
    root = Path(root)
    runs = [reduce_case(c) for c in sorted(root.iterdir())
            if c.name.split("_")[0] in MODELS and (c / "manifest.json").exists()
            and json.loads((c / "manifest.json").read_text(encoding="utf-8")).get("finished") is True]
    for r in runs:
        r["flow_split"].pop("y_mm")
    out = summarize(runs)
    (HERE / "results.json").write_text(json.dumps(out, indent=1, allow_nan=False) + "\n", encoding="utf-8")
    plot(runs)
    print(json.dumps({"pass": out["pass"], "compare": out["porous_against_resolved"]}, indent=1))


def summarize(runs):
    """Rebuild the grid study and comparison from the retained run summaries."""
    flows = mc.CFG["flows_l_min"]
    keys = ("r_heater_mean_k_w", "r_heater_max_k_w", "dp_ports_pa", "dp_fin_block_pa")
    grid = {m: {str(q): {k: study(runs, m, q, k) for k in keys} for q in flows} for m in MODELS.values()}
    compare = []
    for q in flows:
        a, b = finest(runs, "resolved", q), finest(runs, "porous", q)
        if a and b and a["grid"] == b["grid"] == "fine":
            compare.append({"flow_l_min": q, "resolved_grid": a["grid"], "porous_grid": b["grid"],
                            **{f"{k}_resolved": a[k] for k in keys}, **{f"{k}_porous": b[k] for k in keys},
                            **{f"{k}_error_pct": 100 * (b[k] / a[k] - 1) for k in keys},
                            "band_share_resolved": a["flow_split"]["band_share"],
                            "band_share_porous": b["flow_split"]["band_share"]})
    lim = mc.CFG["pass"]["porous_against_resolved_pct"]
    verdict, basis = judge(compare, grid, flows, lim)
    out = {"case": "HT-06", "window_iterations": WINDOW, "pass_limit_pct": lim, "runs": runs, "grid_study": grid,
           "porous_against_resolved": compare, "pass": verdict,
           "all_three_flows": len(compare) == len(flows), "pass_basis": basis}
    return out


def plot(runs):
    import matplotlib

    matplotlib.use("Agg")
    sys.path.insert(0, str(HERE.parent / "common"))
    import style as st
    import matplotlib.pyplot as plt

    fig, (a, b) = plt.subplots(1, 2, figsize=(9.0, 3.4))
    for model, mark, ls in (("resolved", "o", "-"), ("porous", "s", "--")):
        for grid in GRIDS:
            sel = sorted((r for r in runs if r["model"] == model and r["grid"] == grid), key=lambda r: r["flow_l_min"])
            if not sel:
                continue
            a.plot([r["flow_l_min"] for r in sel], [1e3 * r["r_heater_mean_k_w"] for r in sel], ls=ls, marker=mark,
                   color=st.GRID_COLOURS[grid], label=f"{model}, {grid}")
    a.set_xlabel("Flow, whole plate (L/min)")
    a.set_ylabel("Heater mean to inlet (K/kW)")
    a.set_title("Thermal resistance")
    a.legend(fontsize=7)
    for model, ls in (("resolved", "-"), ("porous", "--")):
        r = finest(runs, model, 1.5)
        if r:
            centres = (np.arange(mc.NPITCH) * mc.P / mc.MM).round(3)
            b.plot(centres, r["flow_split"]["fraction_of_mean"], ls=ls, color=st.BLUE if model == "resolved" else st.ORANGE,
                   label=f"{model}, {r['grid']}")
    b.axvspan(0, mc.G["port_half_y"] / mc.MM, color=st.GRID, zorder=0, label="port width")
    b.set_xlabel("Channel centre from plate centre line (mm)")
    b.set_ylabel("Channel flow / mean")
    b.set_title("Manifold flow split, 1.5 L/min")
    b.legend(fontsize=7)
    st.save(fig, HERE / "ht06_resistance_split.png")


if __name__ == "__main__":
    if sys.argv[1] == "--rejudge":          # re-derive the verdict of the committed record; no runs needed
        print(json.dumps(rejudge(), indent=1))
    else:
        main(sys.argv[1])

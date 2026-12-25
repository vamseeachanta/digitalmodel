"""Reduce the VS-01 force histories: python reduce.py <runs folder> <results folder>

For each finished run (folders coarse, medium, fine, medium_wide):

- Cycles are the intervals between upward zero crossings of the lift
  coefficient. Statistics use whole cycles only.
- The window is the last ``CYCLES`` cycles. It is accepted as settled when the
  lift amplitude and the mean drag of its two halves differ by less than
  ``SETTLED`` (relative).
- Mean Cd, half range of Cd, rms Cl (about its mean), lift amplitude, and the
  Strouhal number as one over the mean period (D = U = 1). A Hann-windowed
  spectrum of the lift over the same window checks the frequency.
- Grid triplet uncertainty by ``common/study.py`` (ITTC 7.5-03-01-01, GCI with
  safety factor 1.25); grid size h is 1 / refinement scale.

Writes ``results.json``, ``history_<run>.csv`` (t, Cd, Cl every 0.05 time
units, for the figures) and ``runs.json`` (set-up and manifest of each run).
"""

from __future__ import annotations

import csv
import json
import re
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))
sys.path.insert(0, str(HERE))
import make_case as mc  # noqa: E402
import study  # noqa: E402

CYCLES = 20
SETTLED = 0.005
RUNS = ("coarse", "medium", "fine", "medium_wide", "coarse_tight")    # coarse_tight: p tolerance 1e-7, one non-orthogonal corrector
QUANTITIES = ("Cd_mean", "Cl_rms", "St")
GATE = 0.05                               # issue 1166: mean Cd and St within 5 % of the reference

# "seen": value read in the cited source itself; "secondary": quoted from another paper, original not seen.
REFERENCES = [
    {"id": "qu2013_D9", "short": "Qu et al. 2013, H = 120 D", "plot": "--",
     "citation": "Qu, L., Norberg, C., Davidson, L., Peng, S.-H., Wang, F. (2013). Quantitative numerical analysis "
                 "of flow past a circular cylinder at Reynolds number between 50 and 200. J. Fluids Struct. 39, "
                 "347-370. doi:10.1016/j.jfluidstructs.2013.02.007",
     "locator": "Table 2, case D9 (2-D, H = 120 D, time step 0.005 D/U); recommended set", "kind": "2-D simulation",
     "verified": "seen", "values": {"Cd_mean": 1.319, "Cl_rms": 0.2253, "St": 0.1648}},
    {"id": "qu2013_D1", "short": "Qu et al. 2013, H = 200 D", "plot": None,
     "citation": "Qu et al. (2013), as above", "locator": "Table 2, case D1 (H = 200 D, larger time step)",
     "kind": "2-D simulation", "verified": "seen", "values": {"Cd_mean": 1.310, "Cl_rms": 0.2151, "St": 0.1647}},
    {"id": "qu2013_D4", "short": "Qu et al. 2013, H = 60 D", "plot": None,
     "citation": "Qu et al. (2013), as above", "locator": "Table 2, case D4 (H = 60 D, same time step as D1)",
     "kind": "2-D simulation", "verified": "seen", "values": {"Cd_mean": 1.326, "Cl_rms": 0.2191, "St": 0.1660}},
    {"id": "williamson1988", "short": "Williamson fit (experiment)", "plot": ":",
     "citation": "Williamson, C.H.K. (1996). Vortex dynamics in the cylinder wake. Annu. Rev. Fluid Mech. 28, "
                 "477-539. doi:10.1146/annurev.fl.28.010196.002401; fit from Williamson (1988), Phys. Fluids 31, "
                 "2742. doi:10.1063/1.866978",
     "locator": "1996 review p. 494, Fig. 7a: St = -3.3265/Re + 0.1816 + 1.6e-4 Re, evaluated at Re = 100",
     "kind": "fit to experiments (parallel shedding)", "verified": "seen (1996 review)", "values": {"St": 0.1643}},
    {"id": "norberg2001", "short": "Norberg fit", "plot": ":",
     "citation": "Norberg, C. (2001). Flow around a circular cylinder: aspects of fluctuating lift. J. Fluids "
                 "Struct. 15, 459-469. doi:10.1006/jfls.2000.0367",
     "locator": "Cl' = sqrt(e/30 + e^2/90), e = (Re - Re_c)/Re_c, Re_c = 47.4 as applied by Qu et al. (2013) p. 22",
     "kind": "fit", "verified": "secondary (formula read in Qu et al. 2013)", "values": {"Cl_rms": 0.2251}},
    {"id": "posdziech2007", "short": "Posdziech & Grundmann 2007, H = 140 D", "plot": None,
     "citation": "Posdziech, O., Grundmann, R. (2007). A systematic approach to the numerical calculation of "
                 "fundamental quantities of the two-dimensional flow over a circular cylinder. J. Fluids Struct. "
                 "23, 479-499. doi:10.1016/j.jfluidstructs.2006.09.004",
     "locator": "quoted in Qu et al. (2013) Table 1", "kind": "2-D simulation", "verified": "secondary",
     "values": {"Cd_mean": 1.325, "Cl_rms": 0.228, "St": 0.1644}},
    {"id": "park1998", "short": "Park, Kwon & Choi 1998", "plot": None,
     "citation": "Park, J., Kwon, K., Choi, H. (1998). Numerical solutions of flow past a circular cylinder at "
                 "Reynolds numbers up to 160. KSME Int. J. 12, 1200-1205. doi:10.1007/BF02942594",
     "locator": "quoted in Qu et al. (2013) Table 1", "kind": "2-D simulation", "verified": "secondary",
     "values": {"Cd_mean": 1.33, "St": 0.165}},
    {"id": "henderson1995", "short": "Henderson 1995", "plot": None,
     "citation": "Henderson, R.D. (1995). Details of the drag curve near the onset of vortex shedding. Phys. "
                 "Fluids 7, 2102-2104. doi:10.1063/1.868459",
     "locator": "quoted in Marzouk, arXiv:2410.13892, Table III", "kind": "2-D simulation", "verified": "secondary",
     "values": {"Cd_mean": 1.35}},
]
PRIMARY = {"Cd_mean": "qu2013_D9", "Cl_rms": "qu2013_D9", "St": "williamson1988"}


def coefficients(case):
    """Time, Cd and Cl from the forceCoeffs output (restarts appended in time order)."""
    files = sorted(Path(case).glob("postProcessing/forceCoeffs1/*/coefficient*.dat"),
                   key=lambda p: float(p.parent.name))
    cols, rows = None, []
    for f in files:
        for line in f.read_text(encoding="utf-8").splitlines():
            if line.startswith("#"):
                head = line[1:].split()
                if head and head[0] == "Time":
                    cols = head
            elif line.strip():
                rows.append([float(x) for x in line.split()])
    a = np.array(rows)
    t = a[:, cols.index("Time")]
    keep = np.concatenate([t[1:] > t[:-1], [True]])        # drop repeats at a restart
    return t[keep], a[keep, cols.index("Cd")], a[keep, cols.index("Cl")]


def up_crossings(t, y):
    """Upward zero crossings; zeros followed by a negative sample are a touch, not a crossing."""
    i = np.nonzero((y[:-1] < 0) & (y[1:] >= 0))[0]
    nz = np.flatnonzero(y)
    k = np.searchsorted(nz, i + 1)                         # first nonzero sample at or after i + 1
    after = y[nz[np.minimum(k, nz.size - 1)]]
    i = i[~((y[i + 1] == 0) & (k < nz.size) & (after < 0))]
    return t[i] - y[i] * (t[i + 1] - t[i]) / (y[i + 1] - y[i])


def cycle_stats(t, cd, cl, t0, t1):
    m = (t >= t0) & (t <= t1)
    tt, d, l = t[m], cd[m], cl[m]
    w = np.gradient(tt)                                     # trapezoid-like weights for an even step
    mean = lambda y: float(np.sum(w * y) / np.sum(w))       # noqa: E731
    cl_mean = mean(l)
    return {"Cd_mean": mean(d), "Cd_half_range": float((d.max() - d.min()) / 2), "Cl_mean": cl_mean,
            "Cl_rms": float(np.sqrt(mean((l - cl_mean) ** 2))), "Cl_amplitude": float((l.max() - l.min()) / 2)}


def spectrum_peak(t, y):
    """Peak frequency of a Hann-windowed, zero-padded spectrum, refined by a parabola through the top three bins."""
    dt = float(np.median(np.diff(t)))
    tu = np.arange(t[0], t[-1], dt)
    yu = np.interp(tu, t, y)
    yu = (yu - yu.mean()) * np.hanning(len(yu))
    n = 16 * len(yu)
    p = np.abs(np.fft.rfft(yu, n)) ** 2
    f = np.fft.rfftfreq(n, dt)
    k = int(np.argmax(p[1:])) + 1
    a, b, c = np.log(p[k - 1:k + 2])
    return float(f[k] + 0.5 * (a - c) / (a - 2 * b + c) * (f[1] - f[0]))


def reduce_run(case):
    t, cd, cl = coefficients(case)
    tc = up_crossings(t, cl)
    if len(tc) < CYCLES + 1:
        raise SystemExit(f"{case}: only {len(tc) - 1} lift cycles")
    win = tc[-(CYCLES + 1):]
    half = CYCLES // 2
    whole = cycle_stats(t, cd, cl, win[0], win[-1])
    first = cycle_stats(t, cd, cl, win[0], win[half])
    second = cycle_stats(t, cd, cl, win[half], win[-1])
    periods = np.diff(win)
    out = {**whole, "St": float(1 / periods.mean()), "St_spectrum": spectrum_peak(t[(t >= win[0]) & (t <= win[-1])],
                                                                                    cl[(t >= win[0]) & (t <= win[-1])]),
           "period_spread": float((periods.max() - periods.min()) / periods.mean()),
           "window": [float(win[0]), float(win[-1])], "cycles": CYCLES, "end_time": float(t[-1]),
           "halves": {k: [first[k], second[k]] for k in ("Cd_mean", "Cl_rms", "Cl_amplitude")}}
    out["halves"]["St"] = [float(half / (win[half] - win[0])), float(half / (win[-1] - win[half]))]
    drift = {k: abs(v[1] - v[0]) / abs(v[1]) for k, v in out["halves"].items()}
    out["half_difference"] = drift
    out["settled"] = bool(drift["Cl_amplitude"] < SETTLED and drift["Cd_mean"] < SETTLED)
    # Shedding onset: start of the cycle from which every cycle's lift amplitude stays within 5 % of the
    # settled value (the impulsive-start spike in the first cycle does not count).
    amp = np.array([(cl[(t >= a) & (t <= b)].max() - cl[(t >= a) & (t <= b)].min()) / 2
                    for a, b in zip(tc[:-1], tc[1:])])
    off = np.nonzero(np.abs(amp / whole["Cl_amplitude"] - 1) > 0.05)[0]
    k = int(off[-1]) + 1 if len(off) else 0
    out["t_95pct_amplitude"] = float(tc[k]) if k < len(amp) else None
    return out, (t, cd, cl)


def write_history(path, t, cd, cl, step=0.05):
    tu = np.arange(0.0, t[-1] + 1e-9, step)
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["t", "Cd", "Cl"])
        w.writerows([f"{a:.2f}", f"{b:.5f}", f"{c:.5f}"] for a, b, c in
                    zip(tu, np.interp(tu, t, cd), np.interp(tu, t, cl)))


def main(runs, outdir):
    runs, outdir = Path(runs), Path(outdir)
    outdir.mkdir(parents=True, exist_ok=True)
    res = {"case": "VS-01 laminar cylinder Re 100", "window_cycles": CYCLES, "settled_limit": SETTLED,
           "runs": {}, "grid_uncertainty": {}}
    record = {}
    for name in RUNS:
        case = runs / name
        man = case / "manifest.json"
        if not man.exists() or not json.loads(man.read_text(encoding="utf-8"))["finished"]:
            continue
        r, (t, cd, cl) = reduce_run(case)
        setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
        manifest = json.loads(man.read_text(encoding="utf-8"))
        r.update(grid=setup["grid"], domain=setup["domain"], cells=manifest["cells"], dt=setup["dt"],
                 blockage=setup["blockage"], max_courant=manifest["max_courant"])
        res["runs"][name] = r
        record[name] = {"setup": setup, "manifest": manifest}
        write_history(outdir / f"history_{name}.csv", t, cd, cl)
    trip = [res["runs"].get(g) for g in mc.GRIDS]
    if all(trip):
        h = [1 / mc.GRIDS[g] for g in mc.GRIDS]
        res["grid_uncertainty"] = {k: study.uncertainty(h, [r[k] for r in trip]) for k in
                                   (*QUANTITIES, "Cl_amplitude", "Cd_half_range")}
    if "medium" in res["runs"] and "medium_wide" in res["runs"]:
        a, b = res["runs"]["medium"], res["runs"]["medium_wide"]
        res["domain_effect_pct"] = {k: 100 * (a[k] - b[k]) / b[k] for k in (*QUANTITIES, "Cl_amplitude")}
    if "coarse" in res["runs"] and "coarse_tight" in res["runs"]:
        a, b = res["runs"]["coarse"], res["runs"]["coarse_tight"]
        res["solver_setting_effect_pct"] = {k: 100 * (a[k] - b[k]) / b[k] for k in (*QUANTITIES, "Cl_amplitude")}
    refs = {r["id"]: r for r in REFERENCES}
    if "fine" in res["runs"]:
        f = res["runs"]["fine"]
        res["comparison"] = {k: {"computed_fine": f[k], "reference": refs[PRIMARY[k]]["values"][k],
                                 "reference_id": PRIMARY[k],
                                 "difference_pct": 100 * (f[k] / refs[PRIMARY[k]]["values"][k] - 1),
                                 "limit_pct": 100 * GATE if k != "Cl_rms" else None}
                             for k in QUANTITIES}
        res["gate_pass"] = all(abs(c["difference_pct"]) <= c["limit_pct"]
                               for c in res["comparison"].values() if c["limit_pct"])
    res["references"] = [{k: v for k, v in r.items() if k != "plot"} for r in REFERENCES]
    (outdir / "results.json").write_text(json.dumps(res, indent=1) + "\n", encoding="utf-8")
    (outdir / "runs.json").write_text(json.dumps(record, indent=1) + "\n", encoding="utf-8")
    for n, r in res["runs"].items():
        print(f"{n:12s} cells {r['cells']:7d}  Cd {r['Cd_mean']:.4f}  Cl' {r['Cl_rms']:.4f}  St {r['St']:.4f} "
              f"(spectrum {r['St_spectrum']:.4f})  settled {r['settled']}  window {r['window'][0]:.0f}-{r['window'][1]:.0f}")
    for k, u in res["grid_uncertainty"].items():
        print(f"{k:14s} {u['state']:11s} U_fine {u['U_fine_pct']}")
    return res


if __name__ == "__main__":
    main(*sys.argv[1:3])

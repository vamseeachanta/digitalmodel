#!/usr/bin/env python3
"""Score an ONERA M6 OpenFOAM run against wind-tunnel Cp and NASA SA-neg forces.

Reads the wing-surface VTK written by the ``wingSurface`` function object
(point data Cp, p, wallShearStress), integrates pressure and friction
forces, cuts the seven span stations, and scores Cp against the Schmitt and
Charpin (1979) Test 2308 data as served by NASA's Turbulence Modeling
Resource (``data/tmr_case_2308_experiment_cp.dat``).

Usage:
    postprocess.py score <case_dir> <time> <out.json>
    postprocess.py plot <out_dir> <label=case_dir:time> [<label=case_dir:time> ...]
    postprocess.py scorecard <out.json> <name:cells:score.json> ...   (coarse -> fine)
    postprocess.py plot-convergence <out_dir> <scorecard.json>

Definitions (see README):
- span station y = eta * b, b = 1.47601797621980 (sharp-TE semispan, root chord = 1);
- Cp RMS: CFD interpolated at each experimental tap (same surface, x/c);
- shock position: aft-most x/c on the upper surface where Cp rises through
  the critical value Cp* (M = 0.84), linear interpolation between samples.
"""
from __future__ import annotations

import json
import math
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent.parent
B_SEMI = 1.47601797621980
ETAS = [0.20, 0.44, 0.65, 0.80, 0.90, 0.96, 0.99]
MACH, GAMMA, ALPHA = 0.84, 1.4, math.radians(3.06)
AREF = 1.15315084119231
CP_STAR = 2 / (GAMMA * MACH**2) * (((2 + (GAMMA - 1) * MACH**2) / (GAMMA + 1)) ** (GAMMA / (GAMMA - 1)) - 1)


def positive_int(name, value):
    if (isinstance(value, bool) or not isinstance(value, (int, np.integer))
            or not 0 < int(value) <= sys.maxsize):
        raise ValueError(f"{name} must be a positive integer within the platform index range")
    return int(value)


def finite(name, value):
    if (isinstance(value, bool) or not isinstance(value, (int, float, np.integer, np.floating))
            or not -sys.float_info.max <= value <= sys.float_info.max):
        raise ValueError(f"{name} is not finite or not numeric")
    return float(value)


def dynamic_pressure(fc):
    rho, speed = (finite(k, fc.get(k)) for k in ("rhoInf", "magUInf"))
    if rho <= 0 or speed <= 0:
        raise ValueError("rhoInf and magUInf must be positive")
    q = 0.5 * rho * speed * speed
    if not 0 < q * AREF < math.inf:
        raise ValueError("dynamic pressure outside numeric range")
    return q


def flow_conditions(case: Path) -> dict:
    out = {}
    for line in (case / "flowConditions").read_text().splitlines():
        parts = line.split("//")[0].split()
        if len(parts) >= 2 and parts[0][0].isalpha():
            val = " ".join(parts[1:]).rstrip(";")
            try:
                out[parts[0]] = float(val)
            except ValueError:
                out[parts[0]] = val
    dynamic_pressure(out)
    return out


def read_vtk(path: Path):
    tok = path.read_text(encoding="utf-8").split()
    i = tok.index("POINTS")
    npts = int(tok[i + 1])
    pts = np.array(tok[i + 3:i + 3 + 3 * npts], dtype=float).reshape(npts, 3)
    i = tok.index("POLYGONS")
    npoly = int(tok[i + 1])
    j = i + 3
    if npts < 3 or npoly < 1:
        raise ValueError("empty wing surface")
    polys = []
    for _ in range(npoly):
        n = int(tok[j])
        polys.append([int(v) for v in tok[j + 1:j + 1 + n]])
        if n < 3 or len(polys[-1]) != n or min(polys[-1]) < 0 or max(polys[-1]) >= npts:
            raise ValueError("invalid VTK polygon")
        j += 1 + n
    fields = {}
    i = tok.index("POINT_DATA")
    if int(tok[i + 1]) != npts or not np.isfinite(pts).all():
        raise ValueError("invalid VTK points")
    nf = int(tok[i + 4])
    j = i + 5
    for _ in range(nf):
        name, ncomp, n = tok[j], int(tok[j + 1]), int(tok[j + 2])
        vals = np.array(tok[j + 4:j + 4 + ncomp * n], dtype=float)
        if n != npts or ncomp < 1 or vals.size != n * ncomp or not np.isfinite(vals).all():
            raise ValueError(f"invalid VTK field {name}")
        fields[name] = vals.reshape(n, ncomp) if ncomp > 1 else vals
        j += 4 + ncomp * n
    return pts, polys, fields


def _samples(name, values, shape=None):
    # NumPy promotes mixed [True, 0.5] to floats, losing the Boolean marker.
    if not isinstance(values, np.ndarray) and any(
        isinstance(v, (bool, np.bool_)) for v in np.asarray(values, dtype=object).flat
    ):
        raise ValueError(f"invalid {name} samples")
    a = np.asarray(values)
    if (a.dtype.kind not in "fiu" or not np.isfinite(a).all()
            or (shape is not None and a.shape != shape)):
        raise ValueError(f"invalid {name} samples")
    return a


def integrate(pts, polys, fields, fc) -> dict:
    """Pressure and friction force coefficients. Face normals of the wing patch
    point out of the fluid (into the wing), so the force on the wing is
    +(p - pinf) n dA; wallShearStress (devTau based, Pa) is the stress the
    wall exerts on the fluid, so the friction force on the wing is -tau dA."""
    q = dynamic_pressure(fc)
    if not polys:
        raise ValueError("empty surface")
    pressure = _samples("Cp", fields["Cp"], (len(pts),))
    shear = _samples("wallShearStress", fields["wallShearStress"], (len(pts), 3))
    lift = np.array([-math.sin(ALPHA), 0, math.cos(ALPHA)])
    drag = np.array([math.cos(ALPHA), 0, math.sin(ALPHA)])
    fp = np.zeros(3)
    fv = np.zeros(3)
    area = 0.0
    for poly in polys:
        c = pts[poly].mean(axis=0)
        sa = np.zeros(3)
        for a, b in zip(poly, poly[1:] + poly[:1]):
            sa += 0.5 * np.cross(pts[a] - c, pts[b] - c)
        cp = pressure[poly].mean()
        tau = shear[poly].mean(axis=0)
        fp += cp * q * sa
        fv += -tau * np.linalg.norm(sa)
        area += np.linalg.norm(sa)
    if not 0 < area < math.inf or not np.isfinite([fp, fv]).all():
        raise ValueError("invalid surface area or force")
    den = q * AREF
    return {
        "CL_p": float(fp @ lift / den), "CL_v": float(fv @ lift / den),
        "CD_p": float(fp @ drag / den), "CD_v": float(fv @ drag / den),
        "CL": float((fp + fv) @ lift / den), "CD": float((fp + fv) @ drag / den),
        "wetted_area": area,
    }


def cut_station(pts, polys, cp, y0):
    """Intersect the surface triangulation with the plane y = y0."""
    y0 = finite("y0", y0)
    cp = _samples("Cp", cp, (len(pts),))
    xs, zs, cs = [], [], []
    for poly in polys:
        for a, b in zip(poly, poly[1:] + poly[:1]):
            ya, yb = pts[a, 1] - y0, pts[b, 1] - y0
            if ya == yb or ya * yb > 0:
                continue
            t = ya / (ya - yb)
            xs.append(pts[a, 0] + t * (pts[b, 0] - pts[a, 0]))
            zs.append(pts[a, 2] + t * (pts[b, 2] - pts[a, 2]))
            cs.append(cp[a] + t * (cp[b] - cp[a]))
    if not xs or not np.isfinite([xs, zs, cs]).all():
        raise ValueError("missing or non-finite station cut")
    xs, zs, cs = map(np.array, (xs, zs, cs))
    i_le, i_te = int(np.argmin(xs)), int(np.argmax(xs))
    x_le, z_le, x_te, z_te = xs[i_le], zs[i_le], xs[i_te], zs[i_te]
    chord = x_te - x_le
    if not 0 < chord < math.inf:
        raise ValueError("station chord must be positive and finite")
    xc = (xs - x_le) / chord
    zline = z_le + (z_te - z_le) * xc
    upper = zs >= zline
    out = {}
    for name, mask in (("upper", upper), ("lower", ~upper)):
        order = np.argsort(xc[mask])
        xu, cu = xc[mask][order], cs[mask][order]
        if not len(xu):
            raise ValueError(f"station missing {name} surface")
        keep = np.concatenate([[True], np.diff(xu) > 1e-9])
        out[name] = (xu[keep], cu[keep])
    return out, chord


def read_experiment():
    data = {}
    sec = None
    for line in (HERE / "data" / "tmr_case_2308_experiment_cp.dat").read_text().splitlines():
        if line.startswith("ZONE"):
            sec = int(line.split("Section")[-1].split('"')[0])
            data[sec] = []
        elif sec and line.strip() and line.split()[0][0] in "0123456789-.":
            _, tap, x, z, cp = (float(v) for v in line.split())
            data[sec].append((x, z, cp))
    return {ETAS[s - 1]: np.array(v) for s, v in data.items()}


def shock_position(x, cp):
    """Aft-most x/c in (0.02, 0.98) where Cp rises through Cp* (supersonic -> subsonic)."""
    x, cp = _samples("x/c", x), _samples("Cp", cp)
    if (x.ndim != 1 or x.size < 2 or cp.shape != x.shape
            or x[0] < 0 or x[-1] > 1 or np.any(x[1:] <= x[:-1])):
        raise ValueError("expected finite Cp samples at increasing x/c in [0, 1]")
    pos = None
    for i in range(len(x) - 1):
        if cp[i] < CP_STAR <= cp[i + 1]:
            # Normalize before subtraction so opposite finite extremes do not overflow.
            low, high = float(cp[i]), float(cp[i + 1])
            scale = max(1.0, abs(low), abs(high))
            fraction = (CP_STAR / scale - low / scale) / (high / scale - low / scale)
            crossing = x[i] + fraction * (x[i + 1] - x[i])
            if 0.02 < crossing < 0.98:
                pos = float(crossing)
    return pos


def coeff_window(case: Path, window: int = 200, *, end_step: int | None = None) -> dict:
    """Mean, half-amplitude (max-min)/2 and drift of CL and CD over the last
    ``window`` steps of all forceCoeffs histories, and the forces.dat split."""
    window = positive_int("window", window)
    if end_step is not None:
        end_step = positive_int("end_step", end_step)

    def histories(folder, pattern):
        files = (case / "postProcessing" / folder).glob(pattern)
        return sorted(files, key=lambda f: float(f.parent.name))

    rows = {}
    for f in histories("forceCoeffs", "*/coefficient*.dat"):
        header = None
        for line in f.read_text().splitlines():
            if line.startswith("#") and "Cd" in line and "Cl" in line:
                header = line.lstrip("#").split()
            elif header and line.strip() and not line.startswith("#"):
                v = line.split()
                step = float(v[0])
                if not step.is_integer() or step < 0:
                    raise ValueError("expected integer forceCoeffs time")
                if end_step is None or step <= end_step:
                    rows[int(step)] = (float(v[header.index("Cl")]), float(v[header.index("Cd")]))
    steps = sorted(rows)
    if (len(steps) < 2 * window or steps[-1] - steps[-2 * window] != 2 * window - 1
            or (end_step is not None and steps[-1] != end_step)):
        raise ValueError("need two complete consecutive forceCoeffs windows at the requested step")
    last = steps[-window:]
    prev = steps[-2 * window:-window]
    out = {"last_step": steps[-1], "window": window}
    for k, name in ((0, "CL"), (1, "CD")):
        a = np.array([rows[s][k] for s in last])
        b = np.array([rows[s][k] for s in prev])
        if not np.isfinite([a, b]).all() or a.mean() == 0:
            raise ValueError(f"{name} drift requires finite samples and nonzero final mean")
        out[name] = float(a.mean())
        out[name + "_half_amplitude"] = float((a.max() - a.min()) / 2)
        out[name + "_drift_pct"] = float(abs(a.mean() - b.mean()) / abs(a.mean()) * 100)
    # pressure / viscous split from the forces function object (last written row)
    split = None
    for f in histories("forces", "*/force*.dat"):
        for line in f.read_text().splitlines():
            if line.strip() and not line.startswith("#"):
                v = [float(x) for x in line.replace("(", " ").replace(")", " ").split()]
                if not v[0].is_integer() or v[0] < 0:
                    raise ValueError("expected integer forces time")
                if v[0] <= steps[-1] and (split is None or v[0] >= split[0]):
                    split = v
    if split:
        fc = flow_conditions(case)
        if len(split) < 10 or not np.isfinite(split).all():
            raise ValueError("invalid forces split")
        den = dynamic_pressure(fc) * AREF
        lift = np.array([-math.sin(ALPHA), 0, math.cos(ALPHA)])
        drag = np.array([math.cos(ALPHA), 0, math.sin(ALPHA)])
        pr, vi = np.array(split[4:7]), np.array(split[7:10])
        out["split_step"] = int(split[0])
        out["CD_pressure"] = float(pr @ drag / den)
        out["CD_viscous"] = float(vi @ drag / den)
        out["CL_pressure"] = float(pr @ lift / den)
    if not all(math.isfinite(v) for v in out.values()):
        raise ValueError("force statistics outside numeric range")
    return out


def score(case: Path, time: str) -> dict:
    if not isinstance(time, str) or not time.isdecimal():
        raise ValueError("time must be an integer step")
    fc = flow_conditions(case)
    pts, polys, fields = read_vtk(case / "postProcessing" / "wingSurface" / time / "wing.vtk")
    res = {"case": case.name, "time": time, "coefficients": coeff_window(case, end_step=int(time)),
           "surface_pressure_integral": {k: v for k, v in integrate(pts, polys, fields, fc).items() if k.endswith("_p")},
           "stations": {}}
    exp = read_experiment()
    for eta in ETAS:
        cut, chord = cut_station(pts, polys, fields["Cp"], eta * B_SEMI)
        e = exp[eta]
        errs = []
        for x, z, cpe in e:
            surf = "upper" if z >= 0 else "lower"
            xs, cs = cut[surf]
            errs.append(np.interp(x, xs, cs) - cpe)
        eu = e[e[:, 1] >= 0]
        eu = eu[np.argsort(eu[:, 0])]
        res["stations"][f"{eta:.2f}"] = {
            "cp_rms": float(np.sqrt(np.mean(np.square(errs)))),
            "cp_mean_error": float(np.mean(errs)),
            "n_taps": int(len(e)),
            "shock_xc_cfd": shock_position(*cut["upper"]),
            "shock_xc_exp": shock_position(eu[:, 0], eu[:, 2]),
            "local_chord": float(chord),
        }
    rms = [s["cp_rms"] for s in res["stations"].values()]
    res["cp_rms_all_stations_mean"] = float(np.mean(rms))
    res["cp_star"] = CP_STAR
    return res


def nasa_reference() -> dict:
    """Finest-grid SA-neg CL, CD per code from TMR's combined_forces file."""
    zones, cur = {}, None
    for line in (HERE / "data" / "tmr_sa_neg_forces_case_2308.dat").read_text().splitlines():
        s = line.strip()
        if s.lower().startswith("zone"):
            cur = s.split('"')[1]
            zones[cur] = []
        elif cur and s and not s.startswith("#") and s[0].isdigit():
            v = s.split()
            # columns: N h (h^2, or 1.000 for CFL3D) CL CD CDp CDv CM maxmut
            zones[cur].append((int(v[0]), float(v[3]), float(v[4]), float(v[5]), float(v[6])))
    finest = {z: max(rows) for z, rows in zones.items() if rows}
    ref = finest["CFL3D"]
    cls = [r[1] for z, r in finest.items() if "FUN3D-FE" not in z]
    cds = [r[2] for z, r in finest.items() if "FUN3D-FE" not in z]
    return {
        "basis": "CFL3D SA-neg on the finest (69,206,016-cell) grid, NASA TMR",
        "CL": ref[1], "CD": ref[2], "CDp": ref[3], "CDv": ref[4],
        "band_CL": [min(cls), max(cls)], "band_CD": [min(cds), max(cds)],
        "finest_by_code": {z: {"N": r[0], "CL": r[1], "CD": r[2]} for z, r in finest.items()},
        "all_levels": {z: [{"N": r[0], "CL": r[1], "CD": r[2], "CDp": r[3], "CDv": r[4]} for r in rows]
                       for z, rows in zones.items()},
    }


def scorecard(levels: list[tuple[str, int, Path]]) -> dict:
    """levels: (name, cells, score.json) ordered coarse -> fine."""
    ref = nasa_reference()
    out = {"reference": {k: v for k, v in ref.items() if k != "all_levels"}, "levels": [], "targets": {
        "CL_error_pct_max": 2.0, "CD_error_pct_max": 5.0}}
    if not levels:
        raise ValueError("at least one mesh level is required")
    for name, cells, path in levels:
        cells = positive_int("cell count", cells)
        if out["levels"] and cells <= out["levels"][-1]["cells"]:
            raise ValueError("cell counts must increase from coarse to fine")
        r = json.loads(Path(path).read_text(encoding="utf-8"))
        c = r["coefficients"]
        for q in ("CL", "CD"):
            finite(q, c[q])
            if len(levels) in (2, 3) and c[q] == 0:
                raise ValueError(f"relative convergence requires nonzero {q}")
            for metric in (q + "_half_amplitude", q + "_drift_pct"):
                if finite(metric, c[metric]) < 0:
                    raise ValueError(f"{metric} must be nonnegative")
        for key in ("CD_pressure", "CD_viscous"):
            if key in c:
                finite(key, c[key])
        positive_int("last_step", c["last_step"])
        if finite("cp_rms_all_stations_mean", r["cp_rms_all_stations_mean"]) < 0:
            raise ValueError("negative Cp RMS")
        out["levels"].append({
            "name": name, "cells": cells, "h": cells ** (-1 / 3),
            "CL": c["CL"], "CL_half_amplitude": c["CL_half_amplitude"],
            "CD": c["CD"], "CD_half_amplitude": c["CD_half_amplitude"],
            "CD_pressure": c.get("CD_pressure"), "CD_viscous": c.get("CD_viscous"),
            "CL_error_pct": 100 * (c["CL"] - ref["CL"]) / ref["CL"],
            "CD_error_pct": 100 * (c["CD"] - ref["CD"]) / ref["CD"],
            "last_step": c["last_step"], "drift_pct": {"CL": c["CL_drift_pct"], "CD": c["CD_drift_pct"]},
            "cp_rms_mean": r["cp_rms_all_stations_mean"], "stations": r["stations"],
        })
    lv = out["levels"]
    if len(lv) == 2:
        (c2, f2) = lv
        r = c2["h"] / f2["h"]
        if r <= 1:
            raise ValueError("mesh spacing ratio must exceed one")
        conv = {}
        for q in ("CL", "CD"):
            e = abs(f2[q] - c2[q]) / abs(f2[q])
            conv[q] = {"change_pct": 100 * (f2[q] - c2[q]) / c2[q], "r": r,
                       "gci_two_grid_indicative_pct": 100 * 3.0 * e / (r ** 2 - 1),
                       "note": "two meshes only: order not observed; Roache Fs = 3 with assumed p = 2"}
        out["mesh_convergence"] = conv
    elif len(lv) == 3:
        sys.path.insert(0, str(HERE.parents[2] / "src"))
        from digitalmodel.verification import grid_convergence
        conv = {}
        for q in ("CL", "CD"):
            g = grid_convergence([lv[2]["h"], lv[1]["h"], lv[0]["h"]], [lv[2][q], lv[1][q], lv[0][q]])
            conv[q] = g.to_dict()
        out["mesh_convergence"] = conv
    json.dumps(out, allow_nan=False)
    return out


def plot(out_dir: Path, runs: list[str]) -> None:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    if not runs:
        raise ValueError("plot requires at least one run")
    exp = read_experiment()
    loaded = []
    for spec in runs:
        label, rest = spec.split("=", 1)
        case, time = rest.rsplit(":", 1)
        pts, polys, fields = read_vtk(Path(case) / "postProcessing" / "wingSurface" / time / "wing.vtk")
        loaded.append((label, pts, polys, fields["Cp"]))
    fig, axes = plt.subplots(2, 4, figsize=(16, 7.5), sharey=True)
    for ax, eta in zip(axes.flat, ETAS):
        for idx, (label, pts, polys, cp) in enumerate(loaded):
            ls = ["-", "--", ":", "-."][idx % 4]
            cut, _ = cut_station(pts, polys, cp, eta * B_SEMI)
            for k, surf in enumerate(("upper", "lower")):
                ax.plot(*cut[surf], ls, color=f"C{idx}", lw=1.2, label=label if k == 0 else None)
        e = exp[eta]
        ax.plot(e[:, 0], e[:, 2], "o", ms=3.5, mfc="none", color="k", label="Experiment (Test 2308)")
        ax.axhline(CP_STAR, color="0.6", lw=0.6, ls=":")
        ax.set_title(f"eta = {eta:.2f}")
        ax.set_xlabel("x/c")
        ax.grid(alpha=0.3)
    axes.flat[-1].axis("off")
    for ax in axes[:, 0]:
        ax.set_ylabel("Cp")
    axes[0, 0].invert_yaxis()
    axes[0, 0].legend(fontsize=7, loc="lower right")
    fig.suptitle("ONERA M6, M = 0.84, alpha = 3.06 deg, Re = 14.6 M (root chord): OpenFOAM SA vs experiment")
    fig.tight_layout()
    out_dir.mkdir(parents=True, exist_ok=True)
    fig.savefig(out_dir / "cp_stations.png", dpi=110)
    plt.close(fig)
    print(out_dir / "cp_stations.png")


def plot_convergence(out_dir: Path, scorecard_json: Path) -> None:
    """CL and CD against h = N^(-1/3) for this run and NASA's SA-neg grid families."""
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    sc = json.loads(Path(scorecard_json).read_text(encoding="utf-8"))
    if not sc["levels"]:
        raise ValueError("plot requires at least one mesh level")
    out_dir.mkdir(parents=True, exist_ok=True)
    ref = nasa_reference()
    fig, axes = plt.subplots(1, 2, figsize=(11, 4.2))
    for ax, q in zip(axes, ("CL", "CD")):
        for z, rows in ref["all_levels"].items():
            rows = sorted(rows, key=lambda r: r["N"])
            ax.plot([r["N"] ** (-1 / 3) for r in rows], [r[q] for r in rows], "o-", ms=3, lw=0.8, label=z)
        lv = sc["levels"]
        ax.errorbar([l["h"] for l in lv], [l[q] for l in lv], yerr=[l[q + "_half_amplitude"] for l in lv],
                    fmt="s-", color="k", ms=6, lw=1.8, capsize=3, label="OpenFOAM v2606 (this run)")
        ax.axhline(ref[q], color="0.5", ls=":", lw=0.8)
        ax.set_xlabel("h = N^(-1/3)")
        ax.set_ylabel(q)
        ax.set_xlim(0, 0.03)
        ax.grid(alpha=0.3)
    axes[0].set_ylim(0.24, 0.28)
    axes[1].set_ylim(0.015, 0.03)
    axes[1].legend(fontsize=7)
    fig.suptitle("ONERA M6 Case 2308: forces against mesh size (NASA TMR SA-neg families and this run)")
    fig.tight_layout()
    fig.savefig(out_dir / "forces_vs_h.png", dpi=110)
    plt.close(fig)
    print(out_dir / "forces_vs_h.png")


if __name__ == "__main__":
    if sys.argv[1] == "score":
        r = score(Path(sys.argv[2]), sys.argv[3])
        Path(sys.argv[4]).write_text(json.dumps(r, indent=2, allow_nan=False), encoding="utf-8")
        c = r["coefficients"]
        print(f"CL {c['CL']:.5f} +/- {c['CL_half_amplitude']:.5f} (drift {c['CL_drift_pct']:.3f} %)  "
              f"CD {c['CD']:.5f} +/- {c['CD_half_amplitude']:.5f} (drift {c['CD_drift_pct']:.3f} %)  "
              f"CDp {c.get('CD_pressure', float('nan')):.5f} CDv {c.get('CD_viscous', float('nan')):.5f}")
        for k, s in r["stations"].items():
            print(f"eta {k}: Cp RMS {s['cp_rms']:.4f}  shock CFD {s['shock_xc_cfd']}  exp {s['shock_xc_exp']}")
    elif sys.argv[1] == "scorecard":
        specs = []
        for spec in sys.argv[3:]:
            name, cells, path = spec.split(":")
            specs.append((name, int(cells), Path(path)))
        sc = scorecard(specs)
        Path(sys.argv[2]).write_text(json.dumps(sc, indent=2), encoding="utf-8")
        print(json.dumps({k: v for k, v in sc.items() if k != "levels"}, indent=1)[:1500])
    elif sys.argv[1] == "plot":
        plot(Path(sys.argv[2]), sys.argv[3:])
    elif sys.argv[1] == "plot-convergence":
        plot_convergence(Path(sys.argv[2]), Path(sys.argv[3]))

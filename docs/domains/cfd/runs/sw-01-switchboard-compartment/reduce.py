"""Reduce the SW-01 runs to results.json and the figure, and compare them with IEC TR 60890.

    python reduce.py <runs folder> <this folder>
    python reduce.py --regate <this folder>     # re-apply the checks to the stored results.json

The runs folder holds coarse/, medium/ and fine/ (the grid study) and, when run, the
coarse-grid sensitivity cases named in SENSITIVITY. A run is used only if its manifest
reports a finished solver and the expected number of iterations, and every monitor has
all its samples in the common final window (the last WINDOW iterations, one sample every
OUTPUT_EVERY). Every value is the mean over that window; its half-range is the iterative
uncertainty. The heat balance is the exterior loss integrated over walls and roof at each
sample (wallHeatFlux, radiation included), then averaged; without that record no
heat-balance pass is issued. A restart supersedes the older run's rows after its start time, so
missing rows are never borrowed; the restart times are those of the whole case, so a monitor that wrote no
file in a restart has no rows after it; a non-finite reading makes the run incomplete. The grid uncertainty needs
the same physical inputs (power, ambient, exterior coefficients, emissivities, internal radiation model) recorded on all three grids,
and consistent cell counts (manifest total, measured region counts, setup).

A stored result counts as complete only if it records that window and every required monitor has its
samples; results without a window record give runs_complete = null, and passes that depend on it are
withheld (a shown failure stands). The published files are replaced only when the three grids and every
published sensitivity case are present, and only after all outputs are built.
"""

from __future__ import annotations

import json
import math
import shutil
import sys
import tempfile
from pathlib import Path

import numpy as np

from digitalmodel.common import validate

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
sys.path.insert(0, str(HERE.parent / "common"))
import make_case as mc  # noqa: E402
import study  # noqa: E402

WINDOW = 500                       # iterations
OUTPUT_EVERY = 10                  # function objects write every 10 iterations (make_case.py)
GRIDS = ["coarse", "medium", "fine"]
SENSITIVITY = {"eps_bars_0p1": "bar emissivity 0.1", "eps_bars_0p9": "bar emissivity 0.9",
               "i1600": "1600 A"}          # Table 4 prints each run's recorded power; no multiplier is claimed
# The inputs each label names (make_case --eps-bars / --current, and the i1600 exterior coefficients of the README
# command); every other input is case.yaml's, on the coarse grid with its internal radiation model.
SENSITIVITY_INPUTS = {"eps_bars_0p1": {"emissivity_bars": 0.1}, "eps_bars_0p9": {"emissivity_bars": 0.9},
                      "i1600": {"current_a": 1600.0, "h_out_wall": 2.96, "h_out_roof": 4.20}}
LEVELS = {"Tz0250": 0.25, "Tz0500": 0.5, "Tz0750": 0.75, "Tz0900": 0.9, "Tz0975": 0.975}
SIGMA = 5.670374419e-8
BASIS_INTEGRATED = "integrated exterior flux: wallHeatFlux of walls and roof, summed per sample, then averaged"
NOTE_ESTIMATE = ("estimate only, not a gate: boundary formula h (T - Ta) + eps sigma (T^4 - Ta^4) at the time-averaged "
                 "patch-mean temperature; it misses the spread of T over each face and in time, which raises the T^4 term")


class IncompleteRun(RuntimeError):
    """A run that did not finish, stopped short or lacks samples in the common final window."""


class SetupMismatch(ValueError):
    """A sensitivity run whose recorded inputs are not those its label names; nothing is published."""


def recorded_current(setup: dict) -> float:
    """Bar current (A) implied by a recorded setup: sqrt(per-bar heat / (resistance x AC factor)).

    Accepted: power.per_bar_w and power.resistance_per_bar_ohm positive finite reals (validate.positive refuses
    bool, NaN, None, timedelta, datetime, complex and text); the AC factor is case.yaml's.
    """
    pw = setup["power"]
    per_bar = validate.positive("per_bar_w", pw["per_bar_w"])
    r = validate.positive("resistance_per_bar_ohm", pw["resistance_per_bar_ohm"])
    ac = validate.positive("ac_resistance_factor", mc.CFG["busbars"]["ac_resistance_factor"])
    return math.sqrt(per_bar / (r * ac))


def check_sensitivity(key: str, r: dict) -> None:
    """Refuse a sensitivity record unless its setup has the inputs its label names and case.yaml's otherwise.

    Compared with the expected values: grid name "coarse", the coarse per-region cells, the internal radiation
    model of case.yaml (text, exact), bar current (recorded_current), bar and enclosure emissivity
    (validate.in_range, 0 excluded, 1 included: the view-factor solver divides by them), ambient temperature,
    exterior wall and roof coefficients (validate.positive) and the iterations (case.yaml
    sensitivity_iterations), relative tolerance 1e-6. An unknown key, a missing or malformed input, or any
    difference raises SetupMismatch; every difference is named.
    """
    if key not in SENSITIVITY_INPUTS:
        raise SetupMismatch(f"sensitivity case {key!r} names no inputs to check")
    cfg = mc.CFG
    numbers = {"current_a": validate.positive("current_a", cfg["busbars"]["current_a"]),
               "emissivity_bars": validate.in_range("emissivity_bars", cfg["radiation"]["emissivity_bars"], 0, 1,
                                                    low_inclusive=False),
               "emissivity_enclosure": validate.in_range("emissivity_enclosure",
                                                         cfg["radiation"]["emissivity_enclosure"], 0, 1,
                                                         low_inclusive=False),
               "ambient_k": validate.positive("ambient_k", mc.T_AMB),
               "h_out_wall": validate.positive("h_out_wall", cfg["outside"]["h_wall_w_m2k"]),
               "h_out_roof": validate.positive("h_out_roof", cfg["outside"]["h_roof_w_m2k"]),
               "iterations": validate.positive("iterations", cfg["grids"]["sensitivity_iterations"]),
               **SENSITIVITY_INPUTS[key]}
    setup = r.get("setup") or {}
    try:
        got = {"current_a": recorded_current(setup),
               **{k: validate.in_range(k, setup[k], 0, 1, low_inclusive=False)
                  for k in ("emissivity_bars", "emissivity_enclosure")},
               **{k: validate.positive(k, setup[k]) for k in ("ambient_k", "h_out_wall", "h_out_roof", "iterations")}}
        cells = setup["cells"]
        got_cells = {k: _whole(v) for k, v in cells.items()}
    except (KeyError, TypeError, ValueError, AttributeError) as exc:
        raise SetupMismatch(f"sensitivity case {key!r}: inputs not recorded or invalid ({exc})") from exc
    bad = [f"{k} {got[k]:g}, label needs {v:g}" for k, v in numbers.items() if not math.isclose(got[k], v, rel_tol=1e-6)]
    for k, want in (("grid", "coarse"), ("radiation_model", cfg["radiation"]["model"])):
        if not isinstance(setup.get(k), str) or setup[k] != want:
            bad.append(f"{k} {setup.get(k)!r}, label needs {want!r}")
    want_cells = mc.lattice(mc.GRIDS["coarse"]).counts()
    if got_cells != want_cells:
        bad.append(f"cells {cells!r}, the coarse grid has {want_cells!r}")
    if bad:
        raise SetupMismatch(f"sensitivity case {key!r} ({SENSITIVITY[key]}): " + "; ".join(bad))


def expected_steps(key: str) -> int:
    """Iterations a run must have completed: case.yaml grids.iterations, or sensitivity_iterations."""
    g = mc.CFG["grids"]
    return g["iterations"][key] if key in g["iterations"] else g["sensitivity_iterations"]


def window_times(end: int) -> list[int]:
    return list(range(end - WINDOW + OUTPUT_EVERY, end + 1, OUTPUT_EVERY))


def check_manifest(man: dict, steps: int, where: str = "") -> None:
    if man.get("finished") is not True:
        raise IncompleteRun(f"{where}: solver did not finish (manifest finished = {man.get('finished')!r})")
    if man.get("steps") != steps:
        raise IncompleteRun(f"{where}: {man.get('steps')} iterations, {steps} expected")


def in_window(times, end: int, where: str) -> list[int]:
    """Indices of the rows at the window times. Every window time must be present as that exact iteration
    (the solver steps by one, so a row at 2999.6 is not iteration 3000), and the last row must be at ``end``."""
    want = window_times(end)
    t = [float(x) for x in times]
    if not t or not all(math.isfinite(x) for x in t):
        raise IncompleteRun(f"{where}: no samples or a non-finite sample time")
    at = {int(x): i for i, x in enumerate(t) if x.is_integer()}
    missing = [w for w in want if w not in at]
    if missing or max(t) != end:
        raise IncompleteRun(f"{where}: final window {want[0]} to {end} incomplete "
                            f"(last sample {max(t):g}, {len(missing)} of {len(want)} missing)")
    return [at[w] for w in want]


def stats(v: np.ndarray, where: str = "") -> dict:
    """Summarise one column containing at least two finite real readings."""
    try:
        v = validate.finite_values(where, v)
    except (ValueError, TypeError) as exc:
        if isinstance(v, np.ndarray) and v.dtype.kind == "f" and not np.ma.is_masked(v):
            raise IncompleteRun(f"{where}: {(~np.isfinite(v)).sum()} non-finite readings in the final window") from exc
        raise IncompleteRun(f"{where}: invalid readings in the final window") from exc
    if v.ndim != 1 or len(v) < 2:
        raise IncompleteRun(f"{where}: expected at least two readings in one column")
    half = len(v) // 2
    return {"mean": float(v.mean()), "half_range": float((v.max() - v.min()) / 2),
            "drift": float(v[half:].mean() - v[:half].mean()), "samples": int(len(v))}


def settled(case: Path, name: str, end: int, col: int = 1, offset: float = 0.0) -> dict:
    """Read a finite column at a whole positive end step with a finite offset."""
    end, col = _whole(end), _whole(col)
    if end is None or end <= 0 or col is None or col < 1:
        raise ValueError("end and column must be positive integers")
    offset = validate.finite("offset", offset)
    try:
        rows = mc.history(case, name)
    except mc.RestartOutputMissing as e:
        raise IncompleteRun(str(e)) from e
    idx = in_window([r[0] for r in rows], end, f"{Path(case).name}/{name}")
    where = f"{Path(case).name}/{name}"
    if any(len(rows[i]) <= col for i in idx):
        raise IncompleteRun(f"{where}: missing column {col} in the final window")
    return stats(np.array([rows[i][col] for i in idx]) - offset, where)


def patch_integrals(case: Path, name: str) -> dict:
    """wallHeatFlux rows (time patch min max integral) over every restart: {time: {patch: integral}}.

    Each time takes its patches from one segment only: a restart supersedes the older run after its start
    (make_case.merge_restarts), so a patch the restart did not write is missing, not borrowed. The segments
    are those of the whole case (make_case.segment_starts): a restart that wrote no flux file at all leaves
    the flux after its start missing too.
    """
    files = {float(f.parent.name): f for f in Path(case).glob(f"postProcessing/*/{name}/*/*.dat")}
    if not files:
        raise FileNotFoundError(f"{name} in {case}/postProcessing")
    segments = []
    for start in sorted(set(mc.segment_starts(case)) | set(files)):   # one timeline for the case
        rows: dict = {}
        lines = files[start].read_text(encoding="utf-8").splitlines() if start in files else []
        for line in lines:
            if line.strip() and not line.startswith("#"):
                t, patch, _mn, _mx, integral = line.split()[:5]
                rows.setdefault(float(t), {})[patch] = float(integral)
        segments.append((start, rows))
    return mc.merge_restarts(segments)


def exterior_loss(case: Path, end: int) -> dict:
    """Heat leaving the air through walls and roof, summed per sample, then averaged over the window.

    Assumed: wallHeatFlux includes the radiative flux qr (OpenFOAM source); confirm on a run against the bar side.

    wallHeatFlux is positive into the region (the bars give -145 W), so the loss is minus the sum.
    In steady state the sheet stores no heat, so this is the integrated exterior flux of the boundary.
    """
    try:
        rows = patch_integrals(case, "q_air")
    except mc.RestartOutputMissing as e:
        raise IncompleteRun(str(e)) from e
    times = sorted(rows)
    where = f"{Path(case).name}/q_air"
    idx = in_window(times, end, where)
    gaps = [times[i] for i in idx if not {"walls", "roof"} <= set(rows[times[i]])]
    if gaps:
        raise IncompleteRun(f"{where}: walls or roof missing at {len(gaps)} window times, first {gaps[0]:g}")
    v = np.array([-(rows[times[i]]["walls"] + rows[times[i]]["roof"]) for i in idx])
    return stats(v, where)


def y_plus(case: Path, end: int) -> dict:
    """Wall y+ per patch at the final iteration ``end`` only: {patch: {min, max, mean}}.

    y+ is written at write times, not every sample. The rows follow the whole-case restart timeline
    (make_case.segment_starts, merge_restarts), as history and patch_integrals do: a restart supersedes every
    older row after its start, so a row of a superseded segment is never used, even at ``end``. A patch without
    a finite row at ``end`` in the active segment is absent, and the report prints it as not recorded.
    """
    try:
        starts = mc.segment_starts(case)
    except mc.RestartOutputMissing as e:
        raise IncompleteRun(str(e)) from e
    files = {float(f.parent.name): f for f in Path(case).glob("postProcessing/air/yPlus/*/yPlus.dat")
             if _float(f.parent.name) is not None}
    segments = []
    for start in sorted(set(starts) | set(files)):
        rows: dict = {}
        for line in (files[start].read_text(encoding="utf-8").splitlines() if start in files else []):
            parts = line.split()
            if not parts or line.startswith("#") or len(parts) != 5:
                continue
            try:
                t = validate.finite("time", float(parts[0]))
                vals = [validate.finite(k, float(x)) for k, x in zip(("min", "max", "mean"), parts[2:])]
            except (TypeError, ValueError):
                vals = None                        # an invalid row still supersedes: the patch is not recorded
                t = _float(parts[0])
                if t is None or not math.isfinite(t):
                    continue
            rows.setdefault(t, {})[parts[1]] = None if vals is None else dict(zip(("min", "max", "mean"), vals))
        segments.append((start, rows))
    final = mc.merge_restarts(segments).get(end, {})
    return {patch: v for patch, v in final.items() if v is not None}


def iec(power: float) -> dict:
    """IEC TR 60890 calculation for a finite positive power in watts."""
    power = validate.positive("power", power)
    cfg = mc.CFG["iec_tr_60890"]
    w, d, h = mc.W, mc.D, mc.H
    b = cfg["surface_factor_b"]
    a_e = w * d * b["exposed_top"] + 2 * (w + d) * h * b["exposed_side"]
    ae_k = np.array(cfg["k_from_figure_3"])
    k = float(np.interp(a_e, ae_k[:, 0], ae_k[:, 1]))
    x, dd, c = cfg["exponent_x_no_ventilation"], cfg["factor_d_no_partitions"], cfg["c_at_f_2p8_all_sides_free"]
    dt05 = k * dd * power**x
    return {"A_e_m2": a_e, "f": h**1.35 / (w * d), "k": k, "d": dd, "x": x, "c": c, "P_W": power,
            "dt_0p5_K": dt05, "dt_0p75_K": dt05 * (1 + c) / 2, "dt_1p0_K": c * dt05,
            "k_read_uncertainty": 0.01, "dt_0p5_band_K": [(k - 0.01) * dd * power**x, (k + 0.01) * dd * power**x]}


def reduce_case(case: Path, expected_steps: int) -> dict:
    """Reduce a finished run directory at a positive whole step count.

    Require finite final-window readings and positive finite power, exterior
    coefficients, recorded ambient and mean surface temperatures (K).
    Use the run's ambient for rises, losses and both recommendations.
    The roof recommendation is optional when its Rayleigh number is out of range.
    """
    expected_steps = _whole(expected_steps)
    if expected_steps is None or expected_steps <= 0:
        raise ValueError("expected_steps must be a positive integer")
    case = Path(case)
    setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    man = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    check_manifest(man, expected_steps, case.name)
    end = expected_steps
    ta = validate.positive("ambient_k", setup.get("ambient_k"))
    p = validate.positive("total_w", setup["power"]["total_w"])
    for key in ("h_out_wall", "h_out_roof"):
        validate.positive(key, setup[key])
    out = {"setup": setup, "manifest": man,
           "window": {"first": window_times(end)[0], "last": end, "samples": len(window_times(end))}}
    out["air_rise_K"] = {f"{z:g}": settled(case, n, end, offset=ta) for n, z in LEVELS.items()}
    out["air_mean_rise_K"] = settled(case, "airMean", end, offset=ta)
    out["bars_mean_rise_K"] = settled(case, "bars_volAverage", end, offset=ta)
    out["bars_max_rise_K"] = settled(case, "bars_max", end, offset=ta)
    t_w = validate.positive("T_walls", settled(case, "T_walls", end)["mean"])
    t_r = validate.positive("T_roof", settled(case, "T_roof", end)["mean"])
    eps = mc.CFG["enclosure_m"]["emissivity_outside"]

    def loss(t, h, a):
        return a * (h * (t - ta) + eps * SIGMA * (t**4 - ta**4))

    a_w, a_r = 2 * (mc.W + mc.D) * mc.H, mc.W * mc.D
    q_w, q_r = loss(t_w, setup["h_out_wall"], a_w), loss(t_r, setup["h_out_roof"], a_r)
    estimate = q_w + q_r
    radiated = estimate - setup["h_out_wall"] * a_w * (t_w - ta) - setup["h_out_roof"] * a_r * (t_r - ta)
    out["outside"] = {"wall_rise_K": t_w - ta, "roof_rise_K": t_r - ta, "loss_walls_W": q_w, "loss_roof_W": q_r,
                      "h_wall_suggested": mc.h_vertical(t_w, ambient_k=ta),
                      "h_wall_used": setup["h_out_wall"], "h_roof_used": setup["h_out_roof"],
                      "radiative_part_of_loss": radiated / estimate if estimate else None}
    try:
        out["outside"]["h_roof_suggested"] = mc.h_roof(t_r, ambient_k=ta)
    except mc.RoofCorrelationOutOfRange as exc:
        out["outside"]["h_roof_suggested"] = None
        out["outside"]["h_roof_suggested_reason"] = str(exc)
    try:
        loss = exterior_loss(case, end)
        hb = {"power_W": p, "outer_surfaces_W": loss["mean"], "error_pct": 100 * (loss["mean"] / p - 1),
              "outer_half_range_W": loss["half_range"], "basis": BASIS_INTEGRATED}
    except FileNotFoundError:
        hb = {"power_W": p, "outer_surfaces_W": None, "error_pct": None, "basis": None}
    hb["estimate_from_patch_means_W"] = estimate
    hb["estimate_from_patch_means_pct"] = 100 * (estimate / p - 1)
    hb["estimate_note"] = NOTE_ESTIMATE
    hb["bars_solid_side_W"] = -settled(case, "q_bars", end, 3)["mean"]
    out["heat_balance"] = hb
    out["radiation"] = None
    if setup.get("radiation_model") != "none":
        try:
            qr = {pch: settled(case, f"qr_{pch}", end)["mean"]
                  for pch in ("walls", "roof", "floor", "air_to_bars")}
        except FileNotFoundError:
            pass  # missing evidence is distinct from a disabled model
        else:
            out["radiation"] = {"net_absorbed_W": qr, "bars_radiated_W": -qr["air_to_bars"],
                                "bars_radiated_share": -qr["air_to_bars"] / p, "closure_W": sum(qr.values())}
    out["y_plus"] = y_plus(case, end)
    out["iec"] = iec(p)
    for key, z in (("dt_0p5_K", "0.5"), ("dt_1p0_K", "0.975")):
        out.setdefault("against_iec_pct", {})[key] = 100 * (out["air_rise_K"][z]["mean"] / out["iec"][key] - 1)
    out["c_cfd"] = out["air_rise_K"]["0.975"]["mean"] / out["air_rise_K"]["0.5"]["mean"]
    return out


PHYSICAL_INPUTS = ("power", "ambient_k", "h_out_wall", "h_out_roof", "emissivity_bars", "emissivity_enclosure",
                   "radiation_model")
_ABSENT = object()


def _physical(key, v):
    """A recorded input in comparable form, _ABSENT if unrecorded, None if malformed.

    The model must be viewFactor or none. Temperature and film coefficients must be positive,
    emissivities in [0, 1].
    Power is a flat mapping of finite numbers including a positive total_w.
    """
    if v is _ABSENT:
        return v
    if key == "radiation_model":
        return v if isinstance(v, str) and v in ("viewFactor", "none") else None
    if key == "power":
        if not isinstance(v, dict):
            return None
        try:
            validate.positive("total_w", v.get("total_w"))
            return {k: validate.finite(k, x) for k, x in v.items()}
        except (TypeError, ValueError):
            return None
    try:
        if key in ("emissivity_bars", "emissivity_enclosure"):
            return validate.in_range(key, v, 0, 1)
        return validate.positive(key, v)
    except (TypeError, ValueError):
        return None


def _regions(cells) -> dict | None:
    """A per-region cell breakdown as ints if it names exactly make_case.REGIONS (air, bars) with positive whole
    counts, else None. A mesh with no copper cells cannot give the reported bar temperatures."""
    if not isinstance(cells, dict) or set(cells) != set(mc.REGIONS):
        return None
    out = {k: _whole(v) for k, v in cells.items()}
    return out if all(v is not None and v > 0 for v in out.values()) else None


def grid_fault(res: dict) -> str | None:
    """Why the three folders are not a refinement sequence, or None.

    The cell counts must be positive whole numbers that increase strictly from coarse to fine, and where a
    run's setup records its grid name or cell counts they must match the folder and the manifest. Every
    per-region breakdown that is recorded (setup lattice counts, manifest checkMesh counts) must name exactly
    the air and bars regions with positive whole counts, add up to the manifest total and agree region by
    region. Copies of one solution give no evidence of discretization error. The physical inputs
    (PHYSICAL_INPUTS: power, ambient, exterior coefficients, emissivities, internal radiation model) must be recorded, and recorded
    identically, on all three grids: the five scalars as finite numbers, power as finite fields including
    total_w. Otherwise the change between grids is not shown to be discretization error alone (ITTC 7.5-03-01-01 rev. 05, 3.3: other parameters held fixed); an unrecorded input withholds the study.
    """
    faults, n = [], []
    for g in GRIDS:
        r = res.get(g) or {}
        c = _whole((r.get("manifest") or {}).get("cells_total"))
        n.append(c)
        s = r.get("setup") or {}
        if "grid" in s and s["grid"] != g:
            faults.append(f"the {g} folder holds the {s['grid']!r} setup")
        cs = s.get("cells", _ABSENT)
        if cs is _ABSENT:
            cs = None
        else:                                      # lattice counts per region (make_case.setup)
            cs = _regions(cs)
            if cs is None:
                faults.append(f"the {g} setup region cells are not positive whole counts for {mc.REGIONS}")
            elif c is not None and sum(cs.values()) != c:
                faults.append(f"the {g} setup cells do not add up to the manifest total {c}")
        mcells = (r.get("manifest") or {}).get("cells", _ABSENT)
        if mcells is not _ABSENT:                  # checkMesh counts per region (make_case.execute)
            mcells = _regions(mcells)
            if mcells is None:
                faults.append(f"the {g} measured region cells are not positive whole counts for {mc.REGIONS}")
            elif c is None or sum(mcells.values()) != c:
                faults.append(f"the {g} measured region cells do not add up to the manifest total {c}")
            elif cs is not None and cs != mcells:
                faults.append(f"the {g} measured region cells differ from the setup")
    setups = [(res.get(g) or {}).get("setup") or {} for g in GRIDS]
    for key in PHYSICAL_INPUTS:
        vals = [_physical(key, s.get(key, _ABSENT)) for s in setups]
        if any(v is _ABSENT for v in vals):
            faults.append(f"the physical inputs are not recorded on every grid ({key})")
        elif any(v is None for v in vals):
            faults.append(f"the physical inputs are invalid on one or more grids ({key})")
        elif any(v != vals[0] for v in vals):
            faults.append(f"the physical inputs differ between grids ({key})")
    if any(c is None or c <= 0 for c in n):
        faults.append("cell counts are not positive whole numbers")
    elif not n[0] < n[1] < n[2]:
        faults.append(f"cell counts {n} do not increase strictly from coarse to fine")
    return "; ".join(faults) or None


def grid_study(res: dict) -> dict:
    n = [res[g]["manifest"]["cells_total"] for g in GRIDS]
    fault = grid_fault(res)
    items = {
        "air rise at 0.5 h (K)": lambda r: r["air_rise_K"]["0.5"],
        "air rise at 0.975 h (K)": lambda r: r["air_rise_K"]["0.975"],
        "air rise at 0.75 h (K)": lambda r: r["air_rise_K"]["0.75"],
        "air mean rise (K)": lambda r: r["air_mean_rise_K"],
        "bar mean rise (K)": lambda r: r["bars_mean_rise_K"],
        "bar max rise (K)": lambda r: r["bars_max_rise_K"],
    }
    out = {"cells": n, "refinement_ratios": [_num(lambda: (n[1] / n[0]) ** (1 / 3)),
                                             _num(lambda: (n[2] / n[1]) ** (1 / 3))], "items": {}}
    for name, get in items.items():
        vals = [get(res[g])["mean"] for g in GRIDS]
        if fault:
            u = {"state": f"not established: {fault}", "U_fine_pct": None}
        else:
            u = study.uncertainty([(1.0 / x) ** (1 / 3) for x in n], vals)
        # coarse equal to medium with a different fine value: study.py reports "undefined", U None
        # a fine value of 0 gives no percentage (#7225), as study.uncertainty does for U grid (#6339)
        u_i = _num(lambda: 100 * get(res["fine"])["half_range"] / abs(vals[-1]))
        u_g = u.get("U_fine_pct")
        u["U_iterative_fine_pct"] = u_i
        u["U_numerical_fine_pct"] = math.hypot(u_g, u_i) if u_g is not None and u_i is not None else None
        out["items"][name] = u
    return out


def figure(res: dict, runs: Path, path: Path) -> None:
    """Plot finite air and IEC rises from three grids and the final fine-grid cut to a PNG path.

    Require a runs directory with finite x, y, z, T rows and positive cut and recorded ambient temperatures (K).

    The IEC line is the 5.3.5.2 characteristic between 0.5 h and 1.0 h; below 0.5 h the method gives no value
    (the curve flattens towards zero), so none is drawn.
    """
    end = expected_steps("fine")
    raw = [q for q in (runs / "fine/postProcessing").glob("**/cut/*/T_mid.raw") if _whole(_float(q.parent.name)) == end]
    if not raw:
        raise MissingInput(f"{runs}/fine: no cut/{end}/T_mid.raw for panel (b); published results left unchanged")
    fine = res["fine"]
    ta = validate.positive("ambient_k", fine["setup"].get("ambient_k"))
    d = validate.finite_values("fine cut", np.loadtxt(raw[-1], comments="#", ndmin=2))
    if d.shape[1] != 4 or len(d) < 3 or (d[:, 3] <= 0).any():
        raise ValueError("fine cut requires at least three x, y, z, T rows with positive temperatures in K")
    heights = list(LEVELS.values())
    rises = {g: validate.finite_values("air rise", [res[g]["air_rise_K"][f"{z:g}"]["mean"] for z in heights])
             for g in GRIDS}
    iec_rise = validate.finite_values("IEC rise", [fine["iec"]["dt_0p5_K"], fine["iec"]["dt_1p0_K"]])
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, (a, b) = plt.subplots(1, 2, figsize=(8.0, 3.6), gridspec_kw={"width_ratios": [1, 1.1]})
    for g, style in zip(GRIDS, (":", "--", "-")):
        a.plot(rises[g], heights, style, marker="o", ms=3, label=f"CFD {g}")
    a.plot(iec_rise, [0.5, 1.0], "k-", lw=2, label="IEC TR 60890 (calc.)")
    a.set_xlabel("Air temperature rise (K)")
    a.set_ylabel("Height / enclosure height")
    a.set_ylim(0, 1)
    a.legend(fontsize=7, loc="lower right")
    a.set_title("(a) Plane-averaged air rise", fontsize=9)
    sc = b.tricontourf(d[:, 0], d[:, 2], d[:, 3] - ta, levels=np.linspace(0, 30, 31), cmap="inferno",
                       extend="max")
    fig.colorbar(sc, ax=b, label="Rise (K)")
    b.set_aspect("equal")
    b.set_xlabel("x (m)")
    b.set_ylabel("z (m)")
    b.set_title("(b) Fine grid, plane through the bars", fontsize=9)
    fig.tight_layout()
    fig.savefig(path, dpi=110, format="png")
    plt.close(fig)


def _fmt(v, spec: str) -> str:
    return "not established" if v is None else format(v, spec)


def write_md(out: dict, path: Path) -> None:
    """Render SW-01 summaries with finite readings and positive powers to a Markdown path."""
    g = out["grids"]
    f = g["fine"]
    powers = [validate.positive("total_w", g[k]["setup"]["power"]["total_w"]) for k in GRIDS]
    power_label = f"{powers[0]:.2f} W"
    if len(set(powers)) != 1:
        power_label = f"{powers[0]:.2f}, {powers[1]:.2f} and {powers[2]:.2f} W (coarse to fine)"
    for record in [*g.values(), *out["sensitivity_coarse"].values()]:
        monitors = [*record["air_rise_K"].values(), record["air_mean_rise_K"],
                    record["bars_mean_rise_K"], record["bars_max_rise_K"]]
        for monitor in monitors:
            validate.finite("mean", monitor["mean"])
            validate.non_negative("half_range", monitor["half_range"])
            validate.finite("drift", monitor["drift"])
    i = f["iec"]
    rank_counts = {_whole(g[k]["manifest"].get("ranks")) for k in GRIDS}
    ranks = (f"{rank_counts.pop()} ranks" if len(rank_counts) == 1 and None not in rank_counts
             else "ranks as in the manifests")
    recorded = all("window" in g[k] for k in GRIDS)
    over = (f"the last {out['window_iterations']} iterations" if recorded else
            f"the last {out['window_iterations']} iterations as intended; these runs did not record the window "
            "endpoints, so the alignment is not verified")
    lines = ["# SW-01 results", "",
             "Written by `reduce.py` from `results.json`; README.md explains the case. Calculation comparison with "
             f"IEC TR 60890, not a comparison with measurements. Values are means over {over}; ± is half the range "
             "over that window.", "",
             "| Quantity | Coarse | Medium | Fine |", "|---|---:|---:|---:|",
             "| Cells | " + " | ".join(f"{g[k]['manifest']['cells_total']:,}".replace(",", " ") for k in GRIDS) + " |"]
    for z in ("0.25", "0.5", "0.75", "0.9", "0.975"):
        lines.append(f"| Air rise at {z} h (K) | " + " | ".join(
            f"{g[k]['air_rise_K'][z]['mean']:.3f} ± {g[k]['air_rise_K'][z]['half_range']:.3f}" for k in GRIDS) + " |")
    for lab, key in (("Mean air rise (K)", "air_mean_rise_K"), ("Bar mean rise (K)", "bars_mean_rise_K"),
                     ("Bar maximum rise (K)", "bars_max_rise_K")):
        lines.append(f"| {lab} | " + " | ".join(f"{g[k][key]['mean']:.3f}" for k in GRIDS) + " |")

    def radiation(k, key, fmt):
        if g[k]["setup"].get("radiation_model") == "none":
            return "disabled"
        record = g[k]["radiation"]
        return "not recorded" if record is None else format(validate.finite(key, record[key]), fmt)

    def y_bars(k):
        y = (g[k].get("y_plus") or {}).get("air_to_bars")
        if y is None:
            return "not recorded"
        return f"{validate.finite('y+ mean', y['mean']):.1f} / {validate.finite('y+ max', y['max']):.1f}"

    def hb(k, key, fmt):
        v = g[k]["heat_balance"].get(key)
        return "not recorded" if v is None else format(v, fmt)

    lines += ["| Outer loss, integrated flux (W) | " + " | ".join(hb(k, "outer_surfaces_W", ".2f") for k in GRIDS) + " |",
              "| Heat balance, integrated flux (%) | " + " | ".join(hb(k, "error_pct", "+.2f") for k in GRIDS) + " |",
              "| Outer loss, patch-mean estimate (W) | " + " | ".join(
                  hb(k, "estimate_from_patch_means_W", ".2f") for k in GRIDS) + " |",
              "| Heat balance, patch-mean estimate, not a gate (%) | " + " | ".join(
                  hb(k, "estimate_from_patch_means_pct", "+.2f") for k in GRIDS) + " |",
              "| Bar heat radiated (share) | " + " | ".join(
                  radiation(k, "bars_radiated_share", ".3f") for k in GRIDS) + " |",
              "| Radiation closure (W) | " + " | ".join(radiation(k, "closure_W", "+.2f") for k in GRIDS) + " |",
              "| y+ mean / max, bars | " + " | ".join(y_bars(k) for k in GRIDS) + " |",
              "| Run complete (finished, iterations, final window) | " + " | ".join(
                  {True: "yes", False: "no", None: "not verified (no window record)"}[complete(g[k], k)]
                  for k in GRIDS) + " |",
              f"| Solver wall time (s), {ranks} | " + " | ".join(f"{g[k]['manifest']['wall_s']['solver']:.0f}"
                                                              for k in GRIDS) + " |",
              "", f"Table 1. Grid study at {power_label}.", "",
              "| IEC TR 60890 item | Value |", "|---|---:|",
              f"| A_e (m²) | {i['A_e_m2']:.3f} |", f"| k (read from Figure 3) | {i['k']:.4f} ± 0.01 |",
              f"| x; d; c (c assumed) | {i['x']}; {i['d']:.2f}; {i['c']} |",
              f"| Δt_0.5 (K) | {i['dt_0p5_K']:.2f} ({i['dt_0p5_band_K'][0]:.2f} to {i['dt_0p5_band_K'][1]:.2f}) |",
              f"| Δt_1.0 (K) | {i['dt_1p0_K']:.2f} |",
              f"| Fine grid against Δt_0.5; against Δt_1.0 | {_fmt(f['against_iec_pct']['dt_0p5_K'], '+.1f')} %; "
              f"{_fmt(f['against_iec_pct']['dt_1p0_K'], '+.1f')} % |", "", "Table 2. Calculation and comparison.", "",
              "| Quantity | Behaviour | U grid (%) | U iteration (%) | U numerical (%) |", "|---|---|---:|---:|---:|"]
    for name, u in out["grid_study"]["items"].items():
        ug = "not established" if u.get("U_fine_pct") is None else f"{u['U_fine_pct']:.2f}"
        un = "not established" if u.get("U_numerical_fine_pct") is None else f"{u['U_numerical_fine_pct']:.2f}"
        lines.append(f"| {name} | {u['state']} | {ug} | {_fmt(u['U_iterative_fine_pct'], '.2f')} | {un} |")
    lines += ["", "Table 3. Numerical uncertainty, fine grid.", "",
              "| Coarse-grid case | Power (W) | Rise 0.5 h (K) | Rise 0.975 h (K) | Bar mean rise (K) | Against IEC 0.5 h / 1.0 h "
              "| Heat balance, patch-mean estimate, not a gate (%) |",
              "|---|---:|---:|---:|---:|---:|---:|"]
    for key, r in out["sensitivity_coarse"].items():
        check_sensitivity(key, r)
    for key, r in [("base", g["coarse"])] + list(out["sensitivity_coarse"].items()):
        lab = SENSITIVITY.get(key, "base")
        power = validate.positive("total_w", r["setup"]["power"]["total_w"])
        lines.append(f"| {lab} | {power:.2f} | {r['air_rise_K']['0.5']['mean']:.2f} | "
                     f"{r['air_rise_K']['0.975']['mean']:.2f} | {r['bars_mean_rise_K']['mean']:.1f} | "
                     f"{_fmt(r['against_iec_pct']['dt_0p5_K'], '+.1f')} % / "
                     f"{_fmt(r['against_iec_pct']['dt_1p0_K'], '+.1f')} % | "
                     f"{_fmt(r['heat_balance']['estimate_from_patch_means_pct'], '+.2f')} |")
    lines += ["", "Table 4. Sensitivity, coarse grid.", "", "Checks on the fine grid: "
              + "; ".join(f"{k} = {v if not isinstance(v, float) else round(v, 2)}"
                          for k, v in out["checks_on_fine_grid"].items()) + ".", ""]
    path.write_text("\n".join(lines), encoding="utf-8", newline="\n")


def _whole(v) -> int | None:
    """v as an int if it is a whole finite number (Python or NumPy, not bool), else None."""
    try:
        number = validate.finite("count", v)
    except (TypeError, ValueError):
        return None
    return int(number) if number.is_integer() else None


def _float(text: str) -> float | None:
    """A folder name as a float, or None if it is not a number."""
    try:
        return float(text)
    except ValueError:
        return None


def _finite(v) -> bool:
    """Accept only finite real scalars in recorded numeric fields."""
    try:
        validate.finite("reading", v)
    except (TypeError, ValueError):
        return False
    return True


REQUIRED_MONITORS = ("air_rise_K", "air_mean_rise_K", "bars_mean_rise_K", "bars_max_rise_K")


def complete(r: dict, key: str) -> bool | None:
    """Evidence that the run finished and every required monitor covers the expected final window.

    True: the manifest reports the expected iterations, the stored window is the expected one, and every
    required monitor (five air levels, air mean, bar mean, bar maximum) has that window's samples and finite
    mean, half-range and drift.
    False: any of these is shown to be wrong or missing. None: nothing is wrong but the window is not
    recorded (results reduced before the window was stored), so alignment is not verified.
    """
    steps = expected_steps(key)
    try:
        check_manifest(r.get("manifest") or {}, steps, key)
    except IncompleteRun:
        return False
    want = window_times(steps)
    expect = {"first": want[0], "last": want[-1], "samples": len(want)}
    mons = []
    for name in REQUIRED_MONITORS:
        m = r.get(name)
        if name == "air_rise_K":
            if not isinstance(m, dict) or set(m) != {f"{z:g}" for z in LEVELS.values()}:
                return False
            mons += list(m.values())
        else:
            mons.append(m)
    if not all(isinstance(m, dict) and _whole(m.get("samples")) == expect["samples"]
               and all(_finite(m.get(f)) for f in ("mean", "half_range", "drift")) for m in mons):
        return False
    win = r.get("window")
    if win is None:
        return None
    if not isinstance(win, dict) or any(_whole(win.get(k)) != v for k, v in expect.items()):
        return False
    return True


def _all(states) -> bool | None:
    """False if any is False, None if any is unknown, else True."""
    states = list(states)
    return False if any(s is False for s in states) else (None if any(s is None for s in states) else True)


def _pass(ok: bool | None, evidence: bool | None) -> bool | None:
    """A pass stands only on complete evidence; a shown failure stands regardless; unknown stays unknown."""
    if ok is None:
        return None
    return ok if (evidence is True or not ok) else None


def _num(f) -> float | None:
    """f() as a float if it can be computed and is finite, else None (a malformed summary gives no verdict)."""
    try:
        v = f()
    except (KeyError, TypeError, ValueError, ZeroDivisionError, AttributeError):
        return None
    return float(v) if _finite(v) else None


def _pct(num, den) -> float | None:
    return _num(lambda: 100 * (num / den - 1))


def refresh(r: dict) -> None:
    """Recompute a case's derived percentages from its stored summaries, so a stale cached value cannot stand."""
    p = r["setup"]["power"]["total_w"]
    r["iec"] = iec(p)
    for key, z in (("dt_0p5_K", "0.5"), ("dt_1p0_K", "0.975")):
        r["against_iec_pct"][key] = _pct(r["air_rise_K"][z]["mean"], r["iec"][key])
    hb = r["heat_balance"]
    if hb.get("outer_surfaces_W") is not None or hb.get("error_pct") is not None:
        hb["error_pct"] = _pct(hb.get("outer_surfaces_W"), p)
    hb["estimate_from_patch_means_pct"] = _pct(hb.get("estimate_from_patch_means_W"), p)
    r["c_cfd"] = _num(lambda: r["air_rise_K"]["0.975"]["mean"] / r["air_rise_K"]["0.5"]["mean"])


def checks(out: dict) -> dict:
    """Fine-grid checks. A pass needs complete runs on all grids; the heat balance needs the integrated flux.

    Every checked number is recomputed here from the stored summaries (means, half-ranges, cells, power and
    integrated loss); the cached grid_study and percentages are not trusted.
    """
    res, crit = out["grids"], mc.CFG["pass"]
    fine = res["fine"]
    all_complete = _all(complete(res[g], g) for g in GRIDS)
    u_mid = _num(lambda: grid_study(res)["items"]["air rise at 0.5 h (K)"]["U_numerical_fine_pct"])
    hb = [res[g]["heat_balance"] for g in GRIDS]
    integrated = all(h.get("basis") == BASIS_INTEGRATED for h in hb)
    hb_pct = [_pct(_num(lambda h=h: h["outer_surfaces_W"]), _num(lambda g=g: res[g]["setup"]["power"]["total_w"]))
              for h, g in zip(hb, GRIDS)]
    miss = _pct(_num(lambda: fine["air_rise_K"]["0.5"]["mean"]),
                _num(lambda: iec(fine["setup"]["power"]["total_w"])["dt_0p5_K"]))
    mid_ok = bool(abs(miss) <= crit["mid_height_rise_within_pct_of_iec"]) if _finite(miss) else None
    u_ok = bool(u_mid <= crit["grid_uncertainty_mid_height_rise_pct"]) if _finite(u_mid) else None
    hb_ok = (bool(all(abs(e) <= crit["heat_balance_pct"] for e in hb_pct))
             if integrated and all(e is not None for e in hb_pct) else None)
    return {
        "runs_complete": all_complete,
        "runs_complete_note": None if all_complete is not None else
        "not verified: the stored results have no window record, so equal sample counts cannot show that every "
        "monitor ends at the last iteration; passes that depend on complete runs are withheld",
        "mid_height_rise_against_iec_pct": miss,
        "mid_height_rise_within_limit": _pass(mid_ok, all_complete),
        "numerical_uncertainty_mid_height_pct": u_mid,
        "numerical_uncertainty_within_limit": _pass(u_ok, all_complete),
        "heat_balance_pct_all_grids": hb_pct if integrated else None,
        "heat_balance_within_limit": _pass(hb_ok, all_complete),
        "heat_balance_note": None if integrated else
        "not established: the reduction of these runs used patch-mean temperatures, and their per-face wallHeatFlux "
        "histories were not kept, so the integrated exterior flux cannot be recovered; the patch-mean estimates "
        "(heat_balance.estimate_from_patch_means_pct) do not bound the actual error"}


def regate(outdir: str) -> None:
    """Recompute the study and checks from an existing SW-01 results directory.

    Stored heat balances without the integrated basis are marked as patch-mean estimates. Both files are
    built in a staging folder under ``outdir`` and replace the published pair only when both succeed.
    """
    path = Path(outdir) / "results.json"
    out = json.loads(path.read_text(encoding="utf-8"))
    for key, r in out["sensitivity_coarse"].items():
        if key in SENSITIVITY:
            r["label"] = SENSITIVITY[key]
    for r in [*out["grids"].values(), *out["sensitivity_coarse"].values()]:
        hb = r["heat_balance"]
        if hb.get("basis") != BASIS_INTEGRATED and "estimate_from_patch_means_W" not in hb:
            r["heat_balance"] = {"power_W": hb["power_W"], "outer_surfaces_W": None, "error_pct": None, "basis": None,
                                 "estimate_from_patch_means_W": hb["outer_surfaces_W"],
                                 "estimate_from_patch_means_pct": hb["error_pct"], "estimate_note": NOTE_ESTIMATE,
                                 "bars_solid_side_W": hb["bars_solid_side_W"]}
        refresh(r)
    out["grid_study"] = grid_study(out["grids"])
    out["checks_on_fine_grid"] = checks(out)
    _publish(out, path.parent)


def _publish(out: dict, outdir: Path, runs: Path | None = None) -> None:
    """Publish a reduced SW-01 record to an existing directory, including the figure for fresh runs.

    Keep backups until every replacement succeeds. A locked target is left alone.
    If restoration itself fails, retain the staging directory for recovery.
    """
    stage = Path(tempfile.mkdtemp(prefix=".regate-" if runs is None else ".reduce-", dir=outdir))
    names = ["results.json", "results.md"]
    previous = stage / "previous"
    replaced = []
    failures = []
    try:
        (stage / "results.json").write_text(json.dumps(out, indent=1) + "\n", encoding="utf-8", newline="\n")
        write_md(out, stage / "results.md")
        if runs is not None:
            figure(out["grids"], runs, stage / "profiles.png")
            names.append("profiles.png")

        previous.mkdir()
        for name in names:
            if (outdir / name).exists():
                shutil.copy2(outdir / name, previous / name)
        try:
            for name in names:
                (stage / name).replace(outdir / name)
                replaced.append(name)
        except BaseException as exc:
            for name in reversed(replaced):
                backup = previous / name
                try:
                    if backup.exists():
                        backup.replace(outdir / name)
                    else:
                        (outdir / name).replace(stage / name)
                except OSError as error:
                    failures.append(f"{name}: {error}")
            if failures:
                raise RuntimeError(f"Rollback failed for {failures}. Recovery files in {stage}") from exc
            raise
    finally:
        if not failures:
            shutil.rmtree(stage, ignore_errors=True)


class MissingInput(FileNotFoundError):
    """A run the published set needs is not in the runs folder; nothing is written."""


def main(runs: str, outdir: str) -> None:
    """Reduce every run, then replace results.json, results.md and profiles.png together.

    The three grids are required, and so is every sensitivity case already in the published results.json,
    so that a wrong or partial runs folder cannot replace the published set (the raw runs were not kept).
    All outputs are built in a staging folder unique to this call (under the output folder); the published
    files are restored if a later replacement fails.
    """
    runs, outdir = Path(runs), Path(outdir)
    if not outdir.is_dir():
        raise MissingInput(f"output folder {outdir} does not exist")
    published = outdir / "results.json"
    old = json.loads(published.read_text(encoding="utf-8")) if published.exists() else {}
    need = [*GRIDS, *(old.get("sensitivity_coarse") or {})]
    missing = [k for k in need if not (runs / k / "manifest.json").is_file()]
    if missing:
        raise MissingInput(f"{runs}: no manifest.json for {', '.join(missing)}; published results left unchanged")
    res = {g: reduce_case(runs / g, expected_steps(g)) for g in GRIDS}
    out = {"case": "SW-01", "comparison": "calculation comparison with IEC TR 60890; not validation",
           "window_iterations": WINDOW, "grids": res, "grid_study": grid_study(res)}
    out["checks_on_fine_grid"] = checks(out)
    out["sensitivity_coarse"] = {}
    for key, label in SENSITIVITY.items():
        if (runs / key / "manifest.json").exists():
            r = reduce_case(runs / key, expected_steps(key))
            r["label"] = label
            out["sensitivity_coarse"][key] = r
    _publish(out, outdir, runs)
    print(json.dumps({g: {k: round(res[g]["air_rise_K"][k]["mean"], 3) for k in res[g]["air_rise_K"]}
                      for g in res}, indent=1))


if __name__ == "__main__":
    try:
        if sys.argv[1] == "--regate":
            regate(sys.argv[2])
        else:
            main(*sys.argv[1:3])
    except (MissingInput, IncompleteRun, SetupMismatch) as e:
        sys.exit(f"reduce.py: {e}")

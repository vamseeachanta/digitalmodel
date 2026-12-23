"""Score N diffraction results against the solver-neutral criteria, pair by pair.

The criteria live in ``benchmarks/hydrodynamics/diffraction_criteria.yaml``;
the limits there are defaults pending the owner's confirmation (#1825). This
module holds no limit of its own.

Common result schema (one mapping per program run; every block but
``solver``, ``periods_s`` and ``headings_deg`` is optional, and a block one
result lacks is reported as ``not_compared``)::

    solver           str, e.g. "capytaine"
    version          str
    mesh             {"label": str, "panels": int}
    periods_s        [T1, T2, ...]           wave periods, s
    headings_deg     [b1, ...]               wave headings, deg
    cog_m            [x, y, z]               centre of gravity, m
    hydrostatics     {displacement_m3, waterplane_area_m2, C33, C44, C55}
                     restoring in N/m (C33) and N m/rad (C44, C55)
    added_mass       {dof: [per period]}     diagonal terms, kg or kg m2
    damping          {dof: [per period]}     diagonal terms, N s/m or N m s/rad
    excitation       {dof: [[per period] per heading]}   amplitude per m of wave
    rao              {dof: [[per period] per heading]}   amplitude, m/m or rad/m
    natural_periods_s {dof: T}               s

DOF names are ``surge sway heave roll pitch yaw``. Units shall match across
results; the scorer compares numbers and does not convert.

This scorer is the N-program, criteria-file companion of
:mod:`cross_solver_acceptance`, which grades one pair by physics tier.
"""

from __future__ import annotations

import itertools
import math
from pathlib import Path
from typing import Any, Iterable, Mapping, Sequence

import yaml

__all__ = [
    "DEFAULT_CRITERIA_PATH",
    "DOFS",
    "load_criteria",
    "validate_result",
    "compare_pair",
    "score",
    "mesh_convergence",
    "format_table",
]

DEFAULT_CRITERIA_PATH = (
    Path(__file__).resolve().parents[4] / "benchmarks" / "hydrodynamics" / "diffraction_criteria.yaml"
)
DOFS = ("surge", "sway", "heave", "roll", "pitch", "yaw")
_SERIES = ("added_mass", "damping")
_GRIDDED = ("excitation", "rao")
_HYDROSTATICS = ("displacement_m3", "waterplane_area_m2", "C33", "C44", "C55")


# ---------------------------------------------------------------------------
# Criteria and schema
# ---------------------------------------------------------------------------
def load_criteria(path: str | Path | None = None) -> dict:
    """Read the criteria file; return ``{"agreement_band": x, "by_id": {id: criterion}}``."""
    data = yaml.safe_load(Path(path or DEFAULT_CRITERIA_PATH).read_text(encoding="utf-8"))
    band = float(data["agreement_band"])
    by_id = {c["id"]: c for c in data["criteria"]}
    for cid, c in by_id.items():
        limit = c.get("limit")
        if not isinstance(limit, (int, float)) or isinstance(limit, bool) or limit < 0:
            raise ValueError(f"criterion {cid!r}: limit {limit!r} is not a non-negative number")
    if not 0 <= band:
        raise ValueError("agreement_band shall be non-negative")
    return {"agreement_band": band, "by_id": by_id, "status": data.get("status", "")}


def validate_result(result: Mapping[str, Any]) -> None:
    """Raise ValueError when a result does not fit the common schema."""
    for key in ("solver", "periods_s", "headings_deg"):
        if key not in result:
            raise ValueError(f"result lacks {key!r}")
    n_p, n_h = len(result["periods_s"]), len(result["headings_deg"])
    if n_p == 0 or n_h == 0:
        raise ValueError(f"{result['solver']}: empty period or heading grid")
    for block in _SERIES:
        for dof, values in (result.get(block) or {}).items():
            if dof not in DOFS:
                raise ValueError(f"{result['solver']}: unknown DOF {dof!r} in {block}")
            if len(values) != n_p:
                raise ValueError(f"{result['solver']}: {block}.{dof} has {len(values)} values "
                                 f"for {n_p} periods")
    for block in _GRIDDED:
        for dof, rows in (result.get(block) or {}).items():
            if dof not in DOFS:
                raise ValueError(f"{result['solver']}: unknown DOF {dof!r} in {block}")
            if len(rows) != n_h or any(len(r) != n_p for r in rows):
                raise ValueError(f"{result['solver']}: {block}.{dof} is not {n_h} headings "
                                 f"x {n_p} periods")
    if "cog_m" in result and len(result["cog_m"]) != 3:
        raise ValueError(f"{result['solver']}: cog_m needs three coordinates")


def _label(result: Mapping[str, Any]) -> str:
    mesh = (result.get("mesh") or {}).get("label")
    return f"{result['solver']}[{mesh}]" if mesh else str(result["solver"])


# ---------------------------------------------------------------------------
# Difference measures
# ---------------------------------------------------------------------------
def _finite(*values: float) -> bool:
    return all(isinstance(v, (int, float)) and math.isfinite(v) for v in values)


def _relative(a: float, b: float) -> float:
    if not _finite(a, b):
        return math.nan
    scale = max(abs(a), abs(b))
    return 0.0 if scale == 0 else abs(a - b) / scale


def _peak_relative(a: Sequence[float], b: Sequence[float]) -> tuple[float, int, float]:
    """Peak-normalised difference, the index where it occurs, and the worst local relative."""
    if len(a) != len(b) or not a:
        return math.nan, -1, math.nan
    if not all(_finite(x, y) for x, y in zip(a, b)):
        return math.nan, -1, math.nan
    scale = max(max(abs(x) for x in a), max(abs(y) for y in b))
    diffs = [abs(x - y) for x, y in zip(a, b)]
    worst = max(range(len(diffs)), key=diffs.__getitem__)
    local = max(_relative(x, y) for x, y in zip(a, b))
    return (0.0 if scale == 0 else diffs[worst] / scale), worst, local


def _verdict(difference: float, limit: float, band: float | None) -> str:
    if not math.isfinite(difference):
        return "fail"
    if difference > limit:
        return "fail"
    if band is not None and difference <= band:
        return "agree"
    return "pass"


def _row(pair: str, criterion: str, quantity: str, difference: float, limit: float,
         band: float | None, unit: str = "-", detail: str = "") -> dict:
    return {"pair": pair, "criterion": criterion, "quantity": quantity,
            "difference": difference, "limit": limit, "unit": unit,
            "verdict": _verdict(difference, limit, band), "detail": detail}


def _not_compared(pair: str, criterion: str, quantity: str, limit: float, why: str) -> dict:
    return {"pair": pair, "criterion": criterion, "quantity": quantity, "difference": None,
            "limit": limit, "unit": "-", "verdict": "not_compared", "detail": why}


# ---------------------------------------------------------------------------
# Pair comparison
# ---------------------------------------------------------------------------
def _grid_rows(a, b, pair, crit) -> tuple[list[dict], bool]:
    limit = float(crit["limit"])
    rows, same = [], True
    for key in ("periods_s", "headings_deg"):
        ga, gb = list(a[key]), list(b[key])
        if len(ga) != len(gb):
            rows.append(_row(pair, "grid_identical", key, math.inf, limit, None,
                             detail=f"{len(ga)} vs {len(gb)} points"))
            same = False
            continue
        diff = max((abs(x - y) for x, y in zip(ga, gb)), default=0.0)
        row = _row(pair, "grid_identical", key, diff, limit, None, unit="s" if key == "periods_s" else "deg")
        rows.append(row)
        same &= row["verdict"] != "fail"
    return rows, same


def _peak(values: Sequence[float]) -> tuple[int, float]:
    index = max(range(len(values)), key=lambda i: abs(values[i]))
    return index, abs(values[index])


def compare_pair(a: Mapping[str, Any], b: Mapping[str, Any], criteria: Mapping | None = None) -> list[dict]:
    """Every criterion applied to one pair of results; one row per quantity compared."""
    criteria = criteria or load_criteria()
    validate_result(a)
    validate_result(b)
    by_id, band = criteria["by_id"], criteria["agreement_band"]
    pair = f"{_label(a)} vs {_label(b)}"
    rows, same_grid = _grid_rows(a, b, pair, by_id["grid_identical"])

    crit = by_id["cog"]
    if "cog_m" in a and "cog_m" in b:
        diff = max(abs(x - y) for x, y in zip(a["cog_m"], b["cog_m"])) \
            if _finite(*a["cog_m"], *b["cog_m"]) else math.nan
        rows.append(_row(pair, "cog", "cog_m", diff, float(crit["limit"]), None, unit="m"))
    else:
        rows.append(_not_compared(pair, "cog", "cog_m", crit["limit"], "cog_m missing"))

    crit = by_id["hydrostatics"]
    ha, hb = a.get("hydrostatics") or {}, b.get("hydrostatics") or {}
    for key in _HYDROSTATICS:
        if key in ha and key in hb:
            rows.append(_row(pair, "hydrostatics", key, _relative(ha[key], hb[key]),
                             float(crit["limit"]), band))
        elif key in ha or key in hb:
            rows.append(_not_compared(pair, "hydrostatics", key, crit["limit"], "reported by one only"))

    crit = by_id["natural_period"]
    na, nb = a.get("natural_periods_s") or {}, b.get("natural_periods_s") or {}
    for dof in DOFS:
        if dof in na and dof in nb:
            rows.append(_row(pair, "natural_period", f"natural_period.{dof}",
                             _relative(na[dof], nb[dof]), float(crit["limit"]), band))

    periods = list(a["periods_s"])
    for block in _SERIES + _GRIDDED:
        crit = by_id[block]
        ba, bb = a.get(block) or {}, b.get(block) or {}
        for dof in DOFS:
            if dof not in ba and dof not in bb:
                continue
            if dof not in ba or dof not in bb:
                rows.append(_not_compared(pair, block, f"{block}.{dof}", crit["limit"],
                                          "reported by one only"))
                continue
            if not same_grid:
                rows.append(_not_compared(pair, block, f"{block}.{dof}", crit["limit"],
                                          "grids differ"))
                continue
            if block in _SERIES:
                series = [("", ba[dof], bb[dof])]
            else:
                series = [(f"@{h:g}deg", ra, rb)
                          for h, ra, rb in zip(a["headings_deg"], ba[dof], bb[dof])]
            for suffix, sa, sb in series:
                quantity = f"{block}.{dof}{suffix}"
                diff, worst, local = _peak_relative(sa, sb)
                at = f"worst at T = {periods[worst]:g} s; " if worst >= 0 else ""
                rows.append(_row(pair, block, quantity, diff, float(crit["limit"]), band,
                                 detail=f"{at}worst local relative {local:.3g}"))
                if block == "rao" and math.isfinite(diff):
                    ia, pa = _peak(sa)
                    ib, pb = _peak(sb)
                    pc = by_id["rao_peak_period"]
                    rows.append(_row(pair, "rao_peak_period", quantity, abs(ia - ib),
                                     float(pc["limit"]), None, unit="grid step",
                                     detail=f"peaks at T = {periods[ia]:g} and {periods[ib]:g} s"))
                    rows.append(_row(pair, "rao_peak_amplitude", quantity, _relative(pa, pb),
                                     float(by_id["rao_peak_amplitude"]["limit"]), band))
    return rows


def score(results: Iterable[Mapping[str, Any]], criteria: Mapping | None = None) -> dict:
    """Every pairwise difference among N results, with a verdict per criterion.

    Returns ``{"rows": [...], "pairs": {pair: "pass" | "fail"}, "passes": bool}``.
    A pair passes when none of its rows fails; ``not_compared`` does not fail.
    """
    criteria = criteria or load_criteria()
    results = list(results)
    if len(results) < 2:
        raise ValueError("score needs at least two results")
    labels = [_label(r) for r in results]
    if len(set(labels)) != len(labels):
        raise ValueError(f"result labels are not unique: {labels}")
    rows, pairs = [], {}
    for a, b in itertools.combinations(results, 2):
        pair_rows = compare_pair(a, b, criteria)
        rows += pair_rows
        pairs[pair_rows[0]["pair"]] = "fail" if any(r["verdict"] == "fail" for r in pair_rows) else "pass"
    return {"rows": rows, "pairs": pairs, "passes": all(v == "pass" for v in pairs.values()),
            "criteria_status": criteria.get("status", "")}


def mesh_convergence(coarse: Mapping[str, Any], fine: Mapping[str, Any],
                     criteria: Mapping | None = None, min_panel_ratio: float = 1.5) -> list[dict]:
    """One program on two meshes: every dynamic quantity shall move by less than the dynamic limit."""
    criteria = criteria or load_criteria()
    if coarse["solver"] != fine["solver"]:
        raise ValueError("mesh convergence compares one program with itself")
    crit = criteria["by_id"]["mesh_convergence"]
    limit = float(crit["limit"])
    pair = f"{_label(coarse)} vs {_label(fine)}"
    n_c = (coarse.get("mesh") or {}).get("panels")
    n_f = (fine.get("mesh") or {}).get("panels")
    rows = []
    if not (n_c and n_f and n_f >= min_panel_ratio * n_c):
        rows.append(_row(pair, "mesh_convergence", "panel_ratio", math.inf, limit, None,
                         detail=f"panels {n_c} -> {n_f}; need ratio >= {min_panel_ratio}"))
    for row in compare_pair(coarse, fine, criteria):
        if row["criterion"] in crit["applies_to"]:
            rows.append({**row, "criterion": "mesh_convergence", "limit": limit,
                         "verdict": "not_compared" if row["difference"] is None
                         else _verdict(row["difference"], limit, criteria["agreement_band"])})
        elif row["criterion"] == "grid_identical":
            rows.append(row)
    return rows


def format_table(rows: Sequence[Mapping[str, Any]]) -> str:
    """Markdown table of score rows."""
    out = ["| pair | criterion | quantity | difference | limit | verdict |",
           "|---|---|---|---:|---:|---|"]
    for r in rows:
        d = r["difference"]
        if d is None:
            text = "-"
        elif r["unit"] == "-":
            text = f"{100 * d:.2f} %" if math.isfinite(d) else str(d)
        else:
            text = f"{d:g} {r['unit']}"
        lim = f"{100 * r['limit']:g} %" if r["unit"] == "-" else f"{r['limit']:g} {r['unit']}"
        out.append(f"| {r['pair']} | {r['criterion']} | {r['quantity']} | {text} | {lim} | {r['verdict']} |")
    return "\n".join(out)

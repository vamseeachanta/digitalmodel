"""Answer the twelve line pipe wall checks from the precomputed table.

The table is built by ``scripts/capabilities/build_line_pipe_table.py`` from
the same calculation as ``build_line_pipe_sweep.py``. It holds, for every
catalogue size from NPS 2 to 48, every grade and each check:

* the required wall on a pressure grid (pressure checks) or a depth grid
  (collapse and propagation), in units of 1e-7 mm; and
* for every catalogue wall, the utilisation per unit load (per MPa or per
  metre). Utilisation is exactly linear in load for all twelve checks (the
  builder verifies this), so a listed wall's utilisation at any load in the
  table range is ``load * k`` with no interpolation.

:func:`lookup` answers for any outside diameter:

* ``listed``: a table size at grid loads. Required walls are the direct
  results (to 1e-7 mm).
* ``interpolated``: between two table sizes or between grid loads. Required
  walls are interpolated (log-log in load, t/D linear in diameter) and the
  answer names the direct calculation to run.
* ``outside the table``: beyond the sizes, loads or grades. No value is given;
  nothing is extrapolated.

No interpolation crosses a formula switch or validity limit (the API RP 1111
burst branch at D/t = 15 and the DNV propagation range 15 < D/t2 < 45), and no
interpolated value is given where a neighbouring grid point has no result.

Scope: seamless pipe only (API RP 1111 collapse f_o = 0.70, DNV alpha_fab =
1.00), no corrosion allowance, and the geometry default fabrication
tolerance of 0.125 of the wall. Welded pipe (UOE, UO, TRB, DSAW) needs a
lower f_o or alpha_fab and so a thicker wall; every answer carries this in
its ``scope`` field.
"""

from __future__ import annotations

import bisect
import gzip
import json
import math
from functools import lru_cache
from pathlib import Path
from typing import Optional

from digitalmodel.common import validate

TABLE_PATH = Path(__file__).with_name("data") / "line_pipe_table.json.gz"
UNSUPPORTED, FAILED = -1, -2
DIRECT = (
    "python scripts/capabilities/build_line_pipe_table.py --direct "
    '--od-mm {od_mm} --grade "{grade}" --pressure-mpa {pressure} --depth-m {depth}'
)
_OD_TOL_MM = 1e-6
SCOPE = (
    "seamless pipe only (API RP 1111 f_o 0.70, DNV alpha_fab 1.00); "
    "no corrosion allowance; fabrication tolerance 0.125 of the wall. "
    "Welded pipe needs a thicker wall: run a direct check."
)

__all__ = ["SCOPE", "TABLE_PATH", "load_table", "lookup", "interpolate_load"]


@lru_cache(maxsize=4)
def _load(path: str) -> dict:
    with gzip.open(path, "rt", encoding="utf-8") as handle:
        return json.load(handle)


def load_table(path: Optional[Path] = None) -> dict:
    """Read the compressed table (cached per path)."""
    return _load(str(path or TABLE_PATH))


def _decode(value: int, scale: float):
    if value == UNSUPPORTED:
        return None, "unsupported"
    if value == FAILED:
        return None, "failed"
    return value / scale, None


def _side(d_over_t: float, boundary: float) -> bool:
    return d_over_t <= boundary


def _crossed(boundaries, ratios):
    """First boundary on which the D/t ratios lie on different sides."""
    for b in boundaries:
        if len({_side(r, b) for r in ratios}) > 1:
            return b
    return None


def interpolate_load(nodes, codes, load, scale, od_mm, boundaries):
    """Required wall at ``load`` from one series of grid results.

    Nodes are a nonempty, strictly increasing vector of positive loads.
    The matching codes are positive scaled walls or the -1/-2 sentinels.
    Load must lie within the closed grid. Scale, OD and any D/t boundaries
    must be positive. All inputs must be finite real numbers.

    Returns ``(wall_mm or None, reason or None, interpolated)``. Log-log
    linear between the two neighbouring nodes; an exact node is returned as is.
    """
    nodes = validate.finite_values("nodes", nodes)
    if (
        nodes.ndim != 1
        or not nodes.size
        or nodes[0] <= 0
        or (nodes[1:] <= nodes[:-1]).any()
    ):
        raise ValueError("nodes must be a strictly increasing positive grid")
    load = validate.in_range("load", load, nodes[0], nodes[-1])
    scale = validate.positive("scale", scale)
    od_mm = validate.positive("od_mm", od_mm)
    codes = validate.finite_values("codes", codes)
    if (
        codes.shape != nodes.shape
        or ((codes <= 0) & (codes != UNSUPPORTED) & (codes != FAILED)).any()
    ):
        raise ValueError("codes must give a positive wall or -1/-2 for each node")
    boundaries = validate.finite_values("boundaries", boundaries)
    if boundaries.ndim != 1 or (boundaries <= 0).any():
        raise ValueError("boundaries must be a vector of positive D/t ratios")
    i = bisect.bisect_left(nodes, load)
    if nodes[i] == load:
        value, reason = _decode(float(codes[i]), scale)
        return value, reason, False
    a, b = i - 1, i
    ta, ra = _decode(codes[a], scale)
    tb, rb = _decode(codes[b], scale)
    if ta is None or tb is None:
        return None, "no result at a neighbouring grid point", True
    edge = _crossed(boundaries, (od_mm / ta, od_mm / tb))
    if edge is not None:
        return None, f"crosses D/t = {edge:g} between grid points", True
    f = math.log(load / nodes[a]) / math.log(nodes[b] / nodes[a])
    return math.exp(math.log(ta) + f * (math.log(tb) - math.log(ta))), None, True


def _governing(required, indices, partial=False):
    if partial:
        indices = [i for i in indices if required[i] is not None]
    if not indices or any(required[i] is None for i in indices):
        return None
    largest = max(required[i] for i in indices)
    return [i for i in indices if required[i] == largest]


def _outside(reason, **context):
    return {"status": "outside the table", "reason": reason, **context, "scope": SCOPE}


def lookup(
    grade: str,
    pressure_mpa: float,
    depth_m: float,
    *,
    nps: Optional[float] = None,
    od_mm: Optional[float] = None,
    named_only: bool = False,
    table: Optional[dict] = None,
) -> dict:
    """Answer all twelve checks for one size, grade, design pressure and depth.

    Give a nonblank grade, finite real loads and either a positive NPS or
    positive OD. Unknown grades and out-of-grid loads return outside status.
    The boolean ``named_only`` restricts walls to named schedules or classes.
    An optional table must be a dictionary produced by the table builder.
    ``governing_api_proxies`` identifies the indices in ``governing_by_code``
    that use API resistance in place of an ASME check.
    """
    if not isinstance(grade, str) or not grade.strip():
        raise ValueError("grade must be a nonblank name")
    pressure_mpa = validate.finite("pressure_mpa", pressure_mpa)
    depth_m = validate.finite("depth_m", depth_m)
    if not isinstance(named_only, bool):
        raise TypeError("named_only must be boolean")
    if table is None:
        table = load_table()
    elif not isinstance(table, dict):
        raise TypeError("table must be a table dictionary")
    if (nps is None) == (od_mm is None):
        raise ValueError("give exactly one of nps and od_mm")
    sizes = table["sizes"]
    ods = [s["od_mm"] for s in sizes]
    if nps is not None:
        nps = validate.positive("nps", nps)
        match = [k for k, s in enumerate(sizes) if s["nps"] == nps]
        if not match:
            return _outside(f"NPS {nps:g} is not a table size", nps=nps)
        od_mm = ods[match[0]]
    od_mm = validate.positive("od_mm", od_mm)
    context = {
        "od_mm": od_mm,
        "grade": grade,
        "pressure_mpa": pressure_mpa,
        "depth_m": depth_m,
    }
    if grade not in table["grades"]:
        return _outside(f"grade {grade!r} is not in the table", **context)
    direct = DIRECT.format(
        od_mm=od_mm, grade=grade, pressure=pressure_mpa, depth=depth_m
    )
    loads = {
        "pressure_mpa": (table["pressures_mpa"], pressure_mpa),
        "depth_m": (table["depths_m"], depth_m),
    }
    for name, (nodes, value) in loads.items():
        if not nodes[0] <= value <= nodes[-1]:
            return _outside(
                f"{name} {value:g} outside {nodes[0]:g} to {nodes[-1]:g}",
                direct=direct,
                **context,
            )
    near = [k for k, d in enumerate(ods) if abs(d - od_mm) <= _OD_TOL_MM]
    if near:
        picks = [near[0]]
    else:
        j = bisect.bisect_left(ods, od_mm)
        if j == 0 or j == len(ods):
            return _outside(
                f"od_mm {od_mm:g} outside {ods[0]:g} to {ods[-1]:g}",
                direct=direct,
                **context,
            )
        picks = [j - 1, j]
    g = list(table["grades"]).index(grade)
    scale = table["required_scale"]
    checks = table["checks"]
    axes = set()
    required, reasons = [], []
    for c, check in enumerate(checks):
        source = check.get("same_as", c)
        load_key = check["load"]
        nodes, value = loads[load_key]
        series = []
        for k in picks:
            t, reason, interpolated = interpolate_load(
                nodes,
                table["required"][source][k][g],
                value,
                scale,
                ods[k],
                check["d_over_t_boundaries"],
            )
            if interpolated:
                axes.add(load_key)
            series.append((t, reason))
        if len(picks) == 2:
            axes.add("diameter")
            (t0, r0), (t1, r1) = series
            d0, d1 = ods[picks[0]], ods[picks[1]]
            if t0 is None or t1 is None:
                t, reason = None, r0 or r1
                if reason in ("unsupported", "failed"):
                    reason = f"{reason} at a neighbouring table size"
            elif (
                edge := _crossed(check["d_over_t_boundaries"], (d0 / t0, d1 / t1))
            ) is not None:
                t, reason = None, f"crosses D/t = {edge:g} between table sizes"
            else:
                f = (od_mm - d0) / (d1 - d0)
                t, reason = od_mm * (t0 / d0 + f * (t1 / d1 - t0 / d0)), None
        else:
            t, reason = series[0]
        required.append(t)
        reasons.append(reason)
    status = "listed" if not axes else "interpolated"
    answer = {
        "status": status,
        **context,
        "scope": SCOPE,
        "interpolated": sorted(axes),
        "required_mm": required,
        "reasons": reasons,
        "governing_by_code": {
            code: _governing(
                required, [i for i, ch in enumerate(checks) if ch["code"] == code]
            )
            for code in dict.fromkeys(ch["code"] for ch in checks)
        },
    }
    answer["governing_api_proxies"] = {}
    for code, indices in answer["governing_by_code"].items():
        proxies = [i for i in indices or [] if checks[i]["api_proxy"]]
        if proxies:
            answer["governing_api_proxies"][code] = proxies
    independent = [i for i, ch in enumerate(checks) if not ch["api_proxy"]]
    answer["governing"] = _governing(required, independent)
    answer["governing_supported"] = _governing(required, independent, partial=True)
    if status != "listed":
        answer["direct"] = direct
    if len(picks) == 1:
        answer.update(_walls(table, picks[0], g, loads, named_only))
    return answer


def _walls(table, k, g, loads, named_only):
    """Exact wall utilisations at any load in range: load times k."""
    size = table["sizes"][k]
    keep = [j for j, w in enumerate(size["walls"]) if w["labels"] or not named_only]
    utilisation = []
    for c, check in enumerate(table["checks"]):
        source = check.get("same_as", c)
        per_unit = table["k_per_unit_load"][source][k][g]
        value = loads[check["load"]][1]
        utilisation.append(
            [None if per_unit[j] is None else value * per_unit[j] for j in keep]
        )

    def verdict(values):
        known = [u for u in values if u is not None]
        if known and max(known) > 1:
            return False
        return None if len(known) < len(values) else True

    passing = [verdict(column) for column in zip(*utilisation)]
    first = next((j for j, p in enumerate(passing) if p is not False), None)
    return {
        "nps": size["nps"],
        "walls": [size["walls"][j] for j in keep],
        "utilisation": utilisation,
        "passing": passing,
        "lightest": first if first is not None and passing[first] else None,
    }

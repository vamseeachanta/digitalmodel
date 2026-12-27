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
    body, units      free text, not scored

DOF names are ``surge sway heave roll pitch yaw``. Units shall match across
results; the scorer compares numbers and does not convert. A key, DOF or
hydrostatic term outside these names is rejected, so a misspelling cannot hide
a quantity as "reported by one only". A value that only one result reports is
``not_compared`` when it is finite and fails when it is not.

Criteria are checked on every path, whether read by :func:`load_criteria` or
handed in directly: each required id present, every limit and the agreement
band a finite non-negative real number (bool excluded), the agreement band
and every limit on a relative measure (``relative``, ``peak_relative``) below 1,
since they are fractions (``limit: 5`` meant as 5 % is 500 %), and the
mesh-convergence ``applies_to`` naming exactly the four dynamic quantities,
else ValueError. ``criteria=None`` reads the default file; any other value,
``{}`` included, is checked as given. :func:`load_criteria` also rejects a
mapping key repeated anywhere in the file, any ``<<`` merge key, and any
number that YAML 1.2 (core schema, 10.3.2) would not read as the same number:
PyYAML follows YAML 1.1, which reads ``12:30:00`` as 45000, ``1_0`` as 10 and
``010`` as 8.

Verdicts allow for float rounding only: a difference fails when it exceeds the
limit by more than ``1e-9`` of the limit plus four double-precision ulps of the
magnitude compared (1 for the dimensionless measures, the largest coordinate or
grid value for the absolute ones). So a difference typed exactly on the limit,
such as 1.00 against 0.95 on a 5 % limit, passes, as the criteria file states.
The slack is far below any engineering margin: 5.00793 % against 5 % is 1.6e-3
of the limit above it and fails.

This scorer is the N-program, criteria-file companion of
:mod:`cross_solver_acceptance`, which grades one pair by physics tier.
"""

from __future__ import annotations

import itertools
import math
import numbers
import re
import sys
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
_DYNAMIC = _SERIES + _GRIDDED   # the quantities mesh convergence judges
_HYDROSTATICS = ("displacement_m3", "waterplane_area_m2", "C33", "C44", "C55")
_REQUIRED_CRITERIA = ("grid_identical", "cog", "hydrostatics", "added_mass", "damping",
                      "excitation", "rao", "rao_peak_period", "rao_peak_amplitude",
                      "natural_period", "mesh_convergence")
PAIR_SEPARATOR = " vs "
# Criteria judged on a relative or peak-relative measure: their limits are fractions, below 1.
_FRACTION_CRITERIA = ("hydrostatics", "added_mass", "damping", "excitation", "rao",
                      "rao_peak_amplitude", "natural_period", "mesh_convergence")
# Rounding slack of a verdict (see the module docstring).
_LIMIT_SLACK = 1e-9
_ULP_SLACK = 4 * sys.float_info.epsilon
_RESULT_KEYS = frozenset(("solver", "version", "mesh", "periods_s", "headings_deg", "cog_m",
                          "hydrostatics", "natural_periods_s", "body", "units") + _SERIES + _GRIDDED)


# ---------------------------------------------------------------------------
# Criteria and schema
# ---------------------------------------------------------------------------
class _UniqueKeyLoader(yaml.SafeLoader):
    """Safe loader that rejects a repeated mapping key (YAML 1.2.2, 3.2.1.1); PyYAML keeps the last.

    It also rejects the ``<<`` merge key: PyYAML folds merged mappings into the
    parent before this check could see them, and keeps the last of repeated
    keys there too. The criteria file needs no merges.
    """


def _construct_unique_mapping(loader: _UniqueKeyLoader, node: yaml.MappingNode, deep: bool = False):
    seen = set()
    for key_node, _ in node.value:
        if key_node.tag == "tag:yaml.org,2002:merge":
            raise ValueError(f"criteria file uses a '<<' merge key (line {key_node.start_mark.line + 1}); "
                             "write each key out once")
        key = loader.construct_object(key_node, deep=deep)
        try:
            repeated = key in seen
        except TypeError:  # unhashable key: construct_mapping reports it
            continue
        if repeated:
            raise ValueError(f"criteria file repeats the key {key!r} (line {key_node.start_mark.line + 1})")
        seen.add(key)
    return loader.construct_mapping(node, deep=deep)


_UniqueKeyLoader.add_constructor(yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, _construct_unique_mapping)

# YAML 1.2.2 core schema (10.3.2) int and float forms. A leading-zero decimal such
# as 010 is 10 in YAML 1.2 and 8 in YAML 1.1, so it is rejected as ambiguous.
_YAML12_INT = re.compile(r"[-+]?(0|[1-9][0-9]*)|0o[0-7]+|0x[0-9a-fA-F]+")
_YAML12_FLOAT = re.compile(r"[-+]?(\.[0-9]+|[0-9]+(\.[0-9]*)?)([eE][-+]?[0-9]+)?"
                           r"|[-+]?\.(inf|Inf|INF)|\.(nan|NaN|NAN)")


def _yaml12_number(pattern: re.Pattern, construct):
    def constructor(loader: _UniqueKeyLoader, node: yaml.ScalarNode):
        if not pattern.fullmatch(node.value):
            raise ValueError(f"criteria file number {node.value!r} (line {node.start_mark.line + 1}) "
                             "is read differently by YAML 1.1 and YAML 1.2; write it as a plain "
                             "decimal such as 0.05")
        return construct(loader, node)
    return constructor


_UniqueKeyLoader.add_constructor("tag:yaml.org,2002:int",
                                 _yaml12_number(_YAML12_INT, yaml.SafeLoader.construct_yaml_int))
_UniqueKeyLoader.add_constructor("tag:yaml.org,2002:float",
                                 _yaml12_number(_YAML12_FLOAT, yaml.SafeLoader.construct_yaml_float))


def _check_criteria(criteria: Mapping) -> None:
    """Raise ValueError unless the criteria mapping is usable as given (raw values, no conversion)."""
    band = criteria.get("agreement_band")
    if not _finite(band) or not 0 <= band < 1:
        raise ValueError(f"agreement_band {band!r} is not a finite fraction, at least 0 and below 1")
    by_id = criteria.get("by_id")
    if not isinstance(by_id, Mapping):
        raise ValueError("criteria need a 'by_id' mapping")
    missing = [cid for cid in _REQUIRED_CRITERIA if cid not in by_id]
    if missing:
        raise ValueError(f"criteria lack {missing}")
    for cid, c in by_id.items():
        limit = c.get("limit") if isinstance(c, Mapping) else None
        if not _finite(limit) or limit < 0:
            raise ValueError(f"criterion {cid!r}: limit {limit!r} is not a finite non-negative number")
        if cid in _FRACTION_CRITERIA and limit >= 1:
            raise ValueError(f"criterion {cid!r}: limit {limit!r} is a fraction and shall be below 1 "
                             "(write 5 % as 0.05)")
    applies = by_id["mesh_convergence"].get("applies_to")
    if (not isinstance(applies, (list, tuple)) or not all(isinstance(q, str) for q in applies)
            or sorted(applies) != sorted(_DYNAMIC)):
        raise ValueError(f"criterion 'mesh_convergence': applies_to {applies!r} shall name "
                         f"exactly {list(_DYNAMIC)}")


def load_criteria(path: str | Path | None = None) -> dict:
    """Read the criteria file; return ``{"agreement_band": x, "by_id": {id: criterion}}``."""
    data = yaml.load(Path(path or DEFAULT_CRITERIA_PATH).read_text(encoding="utf-8"),
                     Loader=_UniqueKeyLoader)
    if not isinstance(data, Mapping) or not isinstance(data.get("criteria"), list):
        raise ValueError("criteria file needs a 'criteria' list")
    by_id: dict = {}
    for c in data["criteria"]:
        if not isinstance(c, Mapping) or not isinstance(c.get("id"), str):
            raise ValueError(f"criterion {c!r} needs a string 'id'")
        if c["id"] in by_id:
            raise ValueError(f"duplicate criterion id {c['id']!r}")
        by_id[c["id"]] = c
    criteria = {"agreement_band": data.get("agreement_band"), "by_id": by_id,
                "status": data.get("status", "")}
    _check_criteria(criteria)
    return criteria


def validate_result(result: Mapping[str, Any]) -> None:
    """Raise ValueError when a result does not fit the common schema."""
    for key in ("solver", "periods_s", "headings_deg"):
        if key not in result:
            raise ValueError(f"result lacks {key!r}")
    unknown = sorted(str(k) for k in result if k not in _RESULT_KEYS)
    if unknown:
        raise ValueError(f"{result['solver']}: unknown result keys {unknown}")
    for dof in result.get("natural_periods_s") or {}:
        if dof not in DOFS:
            raise ValueError(f"{result['solver']}: unknown DOF {dof!r} in natural_periods_s")
    for key in result.get("hydrostatics") or {}:
        if key not in _HYDROSTATICS:
            raise ValueError(f"{result['solver']}: unknown hydrostatics term {key!r}")
    def size(values):
        if isinstance(values, (Mapping, str, bytes)):
            raise ValueError(f"{result['solver']}: expected a numeric sequence")
        return len(values)

    n_p, n_h = size(result["periods_s"]), size(result["headings_deg"])
    if n_p == 0 or n_h == 0:
        raise ValueError(f"{result['solver']}: empty period or heading grid")
    for block in _SERIES:
        for dof, values in (result.get(block) or {}).items():
            if dof not in DOFS:
                raise ValueError(f"{result['solver']}: unknown DOF {dof!r} in {block}")
            if size(values) != n_p:
                raise ValueError(f"{result['solver']}: {block}.{dof} has {len(values)} values "
                                 f"for {n_p} periods")
    for block in _GRIDDED:
        for dof, rows in (result.get(block) or {}).items():
            if dof not in DOFS:
                raise ValueError(f"{result['solver']}: unknown DOF {dof!r} in {block}")
            if size(rows) != n_h or any(size(r) != n_p for r in rows):
                raise ValueError(f"{result['solver']}: {block}.{dof} is not {n_h} headings "
                                 f"x {n_p} periods")
    if "cog_m" in result and size(result["cog_m"]) != 3:
        raise ValueError(f"{result['solver']}: cog_m needs three coordinates")


def _label(result: Mapping[str, Any]) -> str:
    mesh = (result.get("mesh") or {}).get("label")
    return f"{result['solver']}[{mesh}]" if mesh else str(result["solver"])


# ---------------------------------------------------------------------------
# Difference measures
# ---------------------------------------------------------------------------
def _finite(*values: Any) -> bool:
    """True when every value is a finite real number (NumPy scalars included, bool excluded)."""
    return all(isinstance(v, numbers.Real) and not isinstance(v, bool) and math.isfinite(v)
               for v in values)


def _count(value: Any) -> bool:
    """True for a positive integer count (NumPy integers included; bool, floats and strings excluded)."""
    return isinstance(value, numbers.Integral) and not isinstance(value, bool) and value > 0


def _relative(a: float, b: float) -> float:
    if not _finite(a, b):
        return math.nan
    a, b = float(a), float(b)
    scale = max(abs(a), abs(b))
    return 0.0 if scale == 0 else abs(a - b) / scale


def _peak_relative(a: Sequence[float], b: Sequence[float]) -> tuple[float, int, float]:
    """Peak-normalised difference, the index where it occurs, and the worst local relative."""
    if len(a) != len(b) or len(a) == 0:
        return math.nan, -1, math.nan
    if not _finite(*a, *b):
        return math.nan, -1, math.nan
    a, b = [float(x) for x in a], [float(y) for y in b]
    scale = max(max(abs(x) for x in a), max(abs(y) for y in b))
    diffs = [abs(x - y) for x, y in zip(a, b)]
    worst = max(range(len(diffs)), key=diffs.__getitem__)
    local = max(_relative(x, y) for x, y in zip(a, b))
    return (0.0 if scale == 0 else diffs[worst] / scale), worst, local


def _slack(threshold: float, scale: float) -> float:
    """Float rounding allowed at a threshold: 1e-9 of it plus four ulps of the magnitude compared."""
    return _LIMIT_SLACK * abs(threshold) + _ULP_SLACK * abs(scale)


def _verdict(difference: float, limit: float, band: float | None, bound: str = "max",
             scale: float = 1.0) -> str:
    """``bound="max"``: the difference shall not exceed the limit; ``"min"``: it shall reach it.

    ``scale`` is the magnitude compared: 1 for a dimensionless measure, the largest
    value for an absolute one. A difference on a threshold within rounding counts as on it.
    """
    if not _finite(difference, limit, scale):
        return "fail"
    if bound == "min":
        return "pass" if difference >= limit - _slack(limit, scale) else "fail"
    if difference > limit + _slack(limit, scale):
        return "fail"
    if band is not None and difference <= band + _slack(band, scale):
        return "agree"
    return "pass"


def _row(pair: str, criterion: str, quantity: str, difference: float, limit: float,
         band: float | None, unit: str = "-", detail: str = "", bound: str = "max",
         scale: float = 1.0) -> dict:
    return {"pair": pair, "criterion": criterion, "quantity": quantity,
            "difference": difference, "limit": limit, "unit": unit, "bound": bound,
            "verdict": _verdict(difference, limit, band, bound, scale), "detail": detail}


def _not_compared(pair: str, criterion: str, quantity: str, limit: float, why: str,
                  unit: str = "-") -> dict:
    return {"pair": pair, "criterion": criterion, "quantity": quantity, "difference": None,
            "limit": limit, "unit": unit, "bound": "max", "verdict": "not_compared", "detail": why}


def _flatten(value: Any) -> list:
    """Scalars, series and heading x period tables (lists or arrays) as one flat list of values."""
    if isinstance(value, (str, bytes, Mapping)) or not isinstance(value, Iterable):
        return [value]
    return [v for item in value for v in _flatten(item)]


def _skipped(pair: str, criterion: str, quantity: str, limit: float, why: str,
             present: Iterable[Any], unit: str = "-") -> dict:
    """``not_compared`` when every value that is present is finite; a failing row when one is not."""
    if _finite(*present):
        return _not_compared(pair, criterion, quantity, limit, why, unit=unit)
    return _row(pair, criterion, quantity, math.nan, float(limit), None, unit=unit,
                detail=f"{why}; a reported value is not finite")


# ---------------------------------------------------------------------------
# Pair comparison
# ---------------------------------------------------------------------------
def _grid_rows(a, b, pair, crit) -> tuple[list[dict], bool]:
    limit = float(crit["limit"])
    rows, same = [], True
    for key, unit in (("periods_s", "s"), ("headings_deg", "deg")):
        ga, gb = list(a[key]), list(b[key])
        if not _finite(*ga, *gb):
            rows.append(_row(pair, "grid_identical", key, math.nan, limit, None, unit=unit,
                             detail="grid point not finite"))
            same = False
            continue
        if len(ga) != len(gb):
            rows.append(_row(pair, "grid_identical", key, math.inf, limit, None, unit=unit,
                             detail=f"{len(ga)} vs {len(gb)} points"))
            same = False
            continue
        diff = max(abs(float(x) - float(y)) for x, y in zip(ga, gb))
        scale = max(abs(float(v)) for v in ga + gb)
        row = _row(pair, "grid_identical", key, diff, limit, None, unit=unit, scale=scale)
        rows.append(row)
        same &= row["verdict"] != "fail"
    return rows, same


def _peak(values: Sequence[float]) -> tuple[int, float]:
    index = max(range(len(values)), key=lambda i: abs(values[i]))
    return index, abs(values[index])


def compare_pair(a: Mapping[str, Any], b: Mapping[str, Any], criteria: Mapping | None = None) -> list[dict]:
    """Every criterion applied to one pair of results; one row per quantity compared."""
    criteria = load_criteria() if criteria is None else criteria
    _check_criteria(criteria)
    validate_result(a)
    validate_result(b)
    by_id, band = criteria["by_id"], criteria["agreement_band"]
    pair = f"{_label(a)}{PAIR_SEPARATOR}{_label(b)}"
    rows, same_grid = _grid_rows(a, b, pair, by_id["grid_identical"])

    crit = by_id["cog"]
    if "cog_m" in a and "cog_m" in b:
        finite = _finite(*a["cog_m"], *b["cog_m"])
        diff = max(abs(float(x) - float(y)) for x, y in zip(a["cog_m"], b["cog_m"])) if finite else math.nan
        scale = max(abs(float(v)) for v in [*a["cog_m"], *b["cog_m"]]) if finite else 0.0
        rows.append(_row(pair, "cog", "cog_m", diff, float(crit["limit"]), None, unit="m", scale=scale))
    else:
        present = _flatten([r["cog_m"] for r in (a, b) if "cog_m" in r])
        rows.append(_skipped(pair, "cog", "cog_m", crit["limit"], "cog_m missing", present, unit="m"))

    crit = by_id["hydrostatics"]
    ha, hb = a.get("hydrostatics") or {}, b.get("hydrostatics") or {}
    for key in _HYDROSTATICS:
        if key in ha and key in hb:
            rows.append(_row(pair, "hydrostatics", key, _relative(ha[key], hb[key]),
                             float(crit["limit"]), band))
        elif key in ha or key in hb:
            rows.append(_skipped(pair, "hydrostatics", key, crit["limit"], "reported by one only",
                                 [h[key] for h in (ha, hb) if key in h]))

    crit = by_id["natural_period"]
    na, nb = a.get("natural_periods_s") or {}, b.get("natural_periods_s") or {}
    for dof in DOFS:
        if dof in na and dof in nb:
            rows.append(_row(pair, "natural_period", f"natural_period.{dof}",
                             _relative(na[dof], nb[dof]), float(crit["limit"]), band))
        elif dof in na or dof in nb:
            rows.append(_skipped(pair, "natural_period", f"natural_period.{dof}", crit["limit"],
                                 "reported by one only", [n[dof] for n in (na, nb) if dof in n]))

    periods = list(a["periods_s"])
    for block in _SERIES + _GRIDDED:
        crit = by_id[block]
        ba, bb = a.get(block) or {}, b.get(block) or {}
        for dof in DOFS:
            if dof not in ba and dof not in bb:
                continue
            present = _flatten([s[dof] for s in (ba, bb) if dof in s])
            if dof not in ba or dof not in bb:
                rows.append(_skipped(pair, block, f"{block}.{dof}", crit["limit"],
                                     "reported by one only", present))
                continue
            if not same_grid:
                rows.append(_skipped(pair, block, f"{block}.{dof}", crit["limit"],
                                     "grids differ", present))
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
    The set passes when no row fails. Labels shall be unique and shall not
    contain the pair separator ``" vs "``, so every pair key is unique.
    """
    criteria = load_criteria() if criteria is None else criteria
    results = list(results)
    if len(results) < 2:
        raise ValueError("score needs at least two results")
    labels = [_label(r) for r in results]
    if len(set(labels)) != len(labels):
        raise ValueError(f"result labels are not unique: {labels}")
    clashing = [label for label in labels if PAIR_SEPARATOR in label]
    if clashing:
        raise ValueError(f"result labels shall not contain {PAIR_SEPARATOR!r}: {clashing}")
    rows, pairs = [], {}
    for a, b in itertools.combinations(results, 2):
        pair_rows = compare_pair(a, b, criteria)
        key = pair_rows[0]["pair"]
        if key in pairs:
            raise ValueError(f"pair key {key!r} is not unique")
        rows += pair_rows
        pairs[key] = "fail" if any(r["verdict"] == "fail" for r in pair_rows) else "pass"
    return {"rows": rows, "pairs": pairs,
            "passes": not any(r["verdict"] == "fail" for r in rows),
            "criteria_status": criteria.get("status", "")}


def mesh_convergence(coarse: Mapping[str, Any], fine: Mapping[str, Any],
                     criteria: Mapping | None = None, min_panel_ratio: float = 1.5) -> list[dict]:
    """One program on two meshes: every dynamic quantity shall move by no more than the dynamic limit.

    Panel counts shall be positive integers (Python or NumPy integers; bool,
    floats and strings fail the panel-ratio row). ``min_panel_ratio`` shall be
    a finite real number of at least 1 (bool excluded), else ValueError.
    """
    criteria = load_criteria() if criteria is None else criteria
    _check_criteria(criteria)
    if not _finite(min_panel_ratio) or min_panel_ratio < 1:
        raise ValueError(f"min_panel_ratio {min_panel_ratio!r} is not a finite number >= 1")
    if coarse["solver"] != fine["solver"]:
        raise ValueError("mesh convergence compares one program with itself")
    crit = criteria["by_id"]["mesh_convergence"]
    limit = float(crit["limit"])
    pair = f"{_label(coarse)}{PAIR_SEPARATOR}{_label(fine)}"
    n_c = (coarse.get("mesh") or {}).get("panels")
    n_f = (fine.get("mesh") or {}).get("panels")
    ratio = int(n_f) / int(n_c) if _count(n_c) and _count(n_f) else math.nan
    # The panel ratio is judged against its own minimum, not the dynamic limit.
    rows = [_row(pair, "mesh_convergence", "panel_ratio", ratio, float(min_panel_ratio), None,
                 unit="ratio", bound="min",
                 detail=f"panels {n_c} -> {n_f}; need ratio >= {min_panel_ratio:g}")]
    for row in compare_pair(coarse, fine, criteria):
        if row["criterion"] in _DYNAMIC:
            rows.append({**row, "criterion": "mesh_convergence", "limit": limit,
                         "verdict": "not_compared" if row["difference"] is None
                         else _verdict(row["difference"], limit, criteria["agreement_band"])})
        elif row["criterion"] == "grid_identical":
            rows.append(row)
    return rows


def _format_value(value: float, unit: str, percent_digits: str) -> str:
    if unit == "-":
        return f"{100 * value:{percent_digits}} %" if math.isfinite(value) else str(value)
    if unit == "ratio":
        return f"{value:g}"
    return f"{value:g} {unit}"


def format_table(rows: Sequence[Mapping[str, Any]]) -> str:
    """Markdown table of score rows; each limit in its row's own unit ("-" is shown as %)."""
    out = ["| pair | criterion | quantity | difference | limit | verdict |",
           "|---|---|---|---:|---:|---|"]
    for r in rows:
        d = r["difference"]
        text = "-" if d is None else _format_value(float(d), r["unit"], ".2f")
        lim = _format_value(float(r["limit"]), r["unit"], "g")
        if r.get("bound") == "min":
            lim = f">= {lim}"
        out.append(f"| {r['pair']} | {r['criterion']} | {r['quantity']} | {text} | {lim} | {r['verdict']} |")
    return "\n".join(out)

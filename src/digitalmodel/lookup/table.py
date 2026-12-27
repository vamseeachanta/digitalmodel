"""Lookup tables built by sweeping a calculation over a rectilinear grid.

A table is a list of row dicts. Each row holds the swept inputs, the fixed
inputs and the outputs of one call. The grid stays rectilinear (every
combination of axis values is evaluated), so :func:`lookup` can interpolate
multilinearly and :func:`spread` can report the range over neighbouring cells.

No dependency beyond the standard library is required. CSV is always written;
Parquet is written when ``pyarrow`` can be imported.
"""

from __future__ import annotations

import bisect
import csv
import itertools
import json
import math
import time
from dataclasses import dataclass, field
from numbers import Integral, Real
from pathlib import Path
from typing import Any, Callable, Iterable, Iterator, Mapping, Optional, Sequence

__all__ = [
    "Table",
    "LookupResult",
    "sweep",
    "lookup",
    "spread",
    "save",
    "read_csv",
]


class Table(list):
    """Rows of a swept calculation (a ``list`` of ``dict``) with grid metadata.

    Attributes:
        inputs: names of the swept axes, in grid order.
        axes: sorted axis values per swept input.
        outputs: numeric output columns, each named once.
        flags: flag columns (pass/fail, validity, regime or step), compared
            by value and never interpolated. An output column holding a
            ``bool`` or text value in any row is a flag whether listed or not.
        fixed: inputs held constant over the sweep.
        meta: free-form provenance (build time, refinement passes, cap).
    """

    def __init__(
        self,
        rows: Iterable[dict] = (),
        *,
        axes: Mapping[str, Sequence[float]],
        outputs: Sequence[str] = (),
        flags: Sequence[str] = (),
        fixed: Optional[Mapping[str, Any]] = None,
        meta: Optional[Mapping[str, Any]] = None,
    ) -> None:
        super().__init__(rows)
        self.axes = {k: sorted(_axis_value(k, v) for v in vals) for k, vals in axes.items()}
        self.inputs = list(self.axes)
        flags = list(dict.fromkeys(flags))
        for c in dict.fromkeys(outputs):
            if c not in flags and any(_is_flag_value(r.get(c)) for r in self):
                flags.append(c)
        self.outputs = [c for c in dict.fromkeys(outputs) if c not in flags]
        self.flags = flags
        self.fixed = dict(fixed or {})
        self.meta = dict(meta or {})
        self._index: Optional[dict] = None

    def sort(self, *, key=None, reverse=False):
        try:
            super().sort(key=key, reverse=reverse)
        finally:
            self._index = None

    def reverse(self):
        self._index = None
        super().reverse()

    def __setitem__(self, key, value):
        self._index = None
        super().__setitem__(key, value)

    # A removal and insertion can restore the length before the next lookup.
    def pop(self, index=-1):
        self._index = None
        return super().pop(index)

    def remove(self, value):
        self._index = None
        super().remove(value)

    def clear(self):
        self._index = None
        super().clear()

    def __delitem__(self, key):
        self._index = None
        super().__delitem__(key)

    # -- indexing ---------------------------------------------------------
    def key(self, row: Mapping[str, Any]) -> tuple:
        return tuple(float(row[a]) for a in self.inputs)

    @property
    def index(self) -> dict:
        """Map from the tuple of swept input values to the row position."""
        if self._index is None or len(self._index) != len(self):
            self._index = {self.key(r): i for i, r in enumerate(self)}
        return self._index

    def row_at(self, idx: Sequence[int]) -> dict:
        """Row at integer axis positions ``idx`` (one per swept input)."""
        k = tuple(self.axes[a][i] for a, i in zip(self.inputs, idx))
        return self[self.index[k]]

    def lines(self, along: str) -> Iterator[list[int]]:
        """Row positions of each grid line parallel to axis ``along``, sorted."""
        if along not in self.axes:
            raise KeyError(f"{along!r} is not a swept axis of this table: {self.inputs}")
        others = [a for a in self.inputs if a != along]
        for combo in itertools.product(*(self.axes[a] for a in others)):
            fixed = dict(zip(others, combo))
            line = []
            for v in self.axes[along]:
                fixed[along] = v
                k = tuple(float(fixed[a]) for a in self.inputs)
                pos = self.index.get(k)
                if pos is not None:
                    line.append(pos)
            yield line

    def inputs_of(self, row: Mapping[str, Any]) -> dict:
        return {a: row[a] for a in self.inputs}


# ---------------------------------------------------------------------------
# Sweep and adaptive refinement
# ---------------------------------------------------------------------------
def _as_outputs(value: Any) -> dict:
    if isinstance(value, Mapping):
        return dict(value)
    return {"value": value}


def _is_flag_value(x: Any) -> bool:
    """``True`` for a bool or text value (including NumPy bool and string scalars)."""
    if isinstance(x, (bool, str, bytes)):
        return True
    kind = getattr(getattr(x, "dtype", None), "kind", None)
    return kind in ("b", "U", "S")


def _flag_key(x: Any) -> Any:
    """A flag value as a comparable key: NaN equals NaN, NumPy scalars become Python."""
    if hasattr(x, "item") and getattr(x, "ndim", 1) == 0:
        x = x.item()
    if isinstance(x, float) and math.isnan(x):
        return "nan"
    return x


def _same_value(a: Any, b: Any) -> bool:
    """Equal by value: numbers compare as floats (NaN equals NaN), others by ``==``."""
    if not (_is_flag_value(a) or _is_flag_value(b)):
        try:
            x, y = float(a), float(b)
        except (TypeError, ValueError):
            pass
        else:
            return x == y or (math.isnan(x) and math.isnan(y))
    return _flag_key(a) == _flag_key(b)


def _num(x: Any) -> float:
    try:
        return float(x)
    except (TypeError, ValueError):
        return math.nan


def _differs(a: dict, b: dict, tol: Mapping[str, float], flags: Sequence[str]) -> float:
    """Score of the difference between two neighbouring rows (0 = refine not needed)."""
    score = 0.0
    for f in flags:
        if _flag_key(a.get(f)) != _flag_key(b.get(f)):
            return math.inf
    for col, limit in tol.items():
        x, y = _num(a.get(col)), _num(b.get(col))
        if math.isnan(x) and math.isnan(y):
            continue
        if math.isnan(x) or math.isnan(y):
            return math.inf
        d = abs(x - y)
        if d > limit:
            score = max(score, d / limit if limit > 0 else math.inf)
    return score


def _midpoint(a: float, b: float, scale: str) -> float:
    if scale == "log" and a > 0 and b > 0:
        return math.sqrt(a * b)
    return 0.5 * (a + b)


def sweep(
    func: Callable[..., Any],
    grid: Mapping[str, Sequence[float]],
    fixed: Optional[Mapping[str, Any]] = None,
    *,
    flags: Sequence[str] = (),
    refine_tol: Optional[Mapping[str, float]] = None,
    refine: bool = True,
    axis_scale: Optional[Mapping[str, str]] = None,
    max_cells: int = 20_000,
    max_passes: int = 6,
    min_step: float = 1e-9,
) -> Table:
    """Evaluate ``func(**fixed, **point)`` at every point of a rectilinear grid.

    Args:
        func: returns a dict of outputs (or a scalar, stored as ``value``).
        grid: axis name to the axis values.
        fixed: keyword inputs held constant (stored in every row).
        flags: flag columns; a change of value between neighbours triggers
            refinement and marks a boundary for :func:`lookup`. Any other
            output holding a bool or text value is a flag of the table too
            (it marks a boundary) but does not trigger refinement.
        refine_tol: output column to the absolute neighbour difference above
            which a midpoint is inserted on that axis.
        refine: ``False`` evaluates the given grid only. Otherwise midpoints
            are added where ``refine_tol`` is exceeded or a ``flags`` column
            flips between neighbours.
        axis_scale: ``"log"`` for a geometric midpoint on that axis.
        max_cells: cap on the number of grid points; refinement stops (and
            ``meta["refine_capped"]`` is set) rather than exceed it.
        max_passes: cap on refinement passes.
        min_step: no midpoint is added between values closer than this
            fraction of the axis range.

    Returns:
        A :class:`Table` (a list of row dicts).
    """
    fixed = dict(fixed or {})
    axis_scale = dict(axis_scale or {})
    axes = {k: sorted({_axis_value(k, v) for v in vals}) for k, vals in grid.items()}
    if not axes:
        raise ValueError("grid must name at least one axis")
    if any(len(v) == 0 for v in axes.values()):
        raise ValueError("every grid axis needs at least one value")
    if math.prod(len(v) for v in axes.values()) > max_cells:
        raise ValueError(f"the base grid already exceeds max_cells={max_cells}")
    names = list(axes)
    cache: dict[tuple, dict] = {}
    t0 = time.perf_counter()
    n_calls = 0

    def evaluate() -> Table:
        nonlocal n_calls
        rows = []
        out_cols: list[str] = []
        for combo in itertools.product(*(axes[a] for a in names)):
            if combo not in cache:
                point = dict(zip(names, combo))
                cache[combo] = _as_outputs(func(**fixed, **point))
                n_calls += 1
            out = cache[combo]
            for c in out:
                if c not in out_cols and c not in flags:
                    out_cols.append(c)
            rows.append({**dict(zip(names, combo)), **fixed, **out})
        return Table(rows, axes=axes, outputs=out_cols, flags=flags, fixed=fixed)

    table = evaluate()
    tol = dict(refine_tol or {})
    passes = 0
    capped = False
    if refine and (tol or flags):
        for _ in range(max_passes):
            candidates: dict[tuple[str, float], float] = {}
            for a in names:
                vals = axes[a]
                span = (vals[-1] - vals[0]) or 1.0
                for line in table.lines(a):
                    for i, j in zip(line, line[1:]):
                        s = _differs(table[i], table[j], tol, flags)
                        if s <= 0:
                            continue
                        lo, hi = float(table[i][a]), float(table[j][a])
                        if hi - lo <= min_step * span:
                            continue
                        m = _midpoint(lo, hi, axis_scale.get(a, "linear"))
                        candidates[(a, m)] = max(candidates.get((a, m), 0.0), s)
            if not candidates:
                break
            sizes = {a: len(axes[a]) for a in names}
            accepted: dict[str, list[float]] = {a: [] for a in names}
            for (a, m), _s in sorted(candidates.items(), key=lambda kv: -kv[1]):
                trial = dict(sizes)
                trial[a] += 1
                if math.prod(trial.values()) > max_cells:
                    capped = True
                    continue
                sizes = trial
                accepted[a].append(m)
            if not any(accepted.values()):
                capped = True
                break
            for a, new in accepted.items():
                axes[a] = sorted(set(axes[a]) | set(new))
            table = evaluate()
            passes += 1
    table.meta.update(
        {
            "cells": len(table),
            "function_calls": n_calls,
            "refine_passes": passes,
            "refine_capped": capped,
            "max_cells": max_cells,
            "build_seconds": time.perf_counter() - t0,
        }
    )
    return table


# ---------------------------------------------------------------------------
# Interpolation and spread
# ---------------------------------------------------------------------------
@dataclass
class LookupResult:
    """Interpolated outputs at a point, with the reasons not to trust them."""

    values: dict
    outside_grid: list = field(default_factory=list)  # axes where the point was clamped
    flag_boundary: list = field(default_factory=list)  # flags that differ over the cell
    flags: dict = field(default_factory=dict)  # flag value where uniform over the cell
    cell: list = field(default_factory=list)  # inputs of the cell corners
    nan_outputs: list = field(default_factory=list)  # outputs with a NaN weighted corner
    nonfinite_mix: list = field(default_factory=list)  # finite and inf/NaN corners mixed, or NaN
    checks_failed: list = field(default_factory=list)  # reasons from the table's lookup check
    bool_mix: list = field(default_factory=list)  # boolean outputs that differ over the cell

    def apply_cell(self, row: Mapping[str, Any]) -> None:
        """Use point values for nonlinear outputs, retaining corner warnings."""
        for name in self.values:
            if name in row and name not in self.bool_mix:
                self.values[name] = row[name]
                if math.isnan(_num(row[name])) and name not in self.nan_outputs:
                    self.nan_outputs.append(name)
        for name, value in list(self.flags.items()):
            if name in row and not _same_value(value, row[name]):
                self.flag_boundary.append(name)
                self.flags[name] = row[name]

    @property
    def trusted(self) -> bool:
        return not (self.outside_grid or self.flag_boundary or self.nonfinite_mix
                    or self.checks_failed or self.bool_mix or self.nan_outputs)


def _is_bool(x: Any) -> bool:
    """True for a Python or NumPy boolean (not for 0/1 numbers)."""
    return isinstance(x, bool) or getattr(getattr(x, "dtype", None), "kind", None) == "b"


def _coord(point: Mapping[str, Any], axis: str) -> float:
    """``point[axis]`` as a float; a NaN or infinite value is refused."""
    return _axis_value(axis, point[axis])


def _axis_value(axis: str, value: Any) -> float:
    if (_is_bool(value) or not isinstance(value, Real)
            or getattr(getattr(value, "dtype", None), "kind", None) == "m"):
        raise ValueError(f"axis {axis!r} requires a real number")
    try:
        x = float(value)
    except OverflowError as exc:
        raise ValueError(f"axis {axis!r} is out of range") from exc
    if not math.isfinite(x):
        raise ValueError(f"axis {axis!r} has a non-finite value {x!r}")
    return x


def _bracket(vals: Sequence[float], x: float) -> tuple[int, float, bool]:
    """Lower index, weight of the upper node and whether ``x`` was clamped."""
    n = len(vals)
    if n == 1:
        return 0, 0.0, x != vals[0]
    if x < vals[0]:
        return 0, 0.0, True
    if x > vals[-1]:
        return n - 2, 1.0, True
    i = min(bisect.bisect_right(vals, x) - 1, n - 2)
    w = (x - vals[i]) / (vals[i + 1] - vals[i])
    return i, w, False


def lookup(
    table: Table, point: Mapping[str, float], outputs: Optional[Sequence[str]] = None,
    *, log_axes: Sequence[str] = (),
) -> LookupResult:
    """Multilinear interpolation of ``outputs`` at ``point``.

    Axes listed in ``log_axes`` use logarithmic distances between positive nodes.
    The F101 defect and wall sizing tables evaluate trusted off-node
    outputs at the requested geometry using their cell functions.
    Points outside an axis range are clamped to the edge and that axis is
    listed in ``outside_grid``. Flags that are not equal at every corner of
    the enclosing cell are listed in ``flag_boundary``: the interpolated value
    then mixes two regimes and must not be used without a direct call.
    Flags are compared by value, so a step or regime column can be a flag.
    An output with a NaN at a corner of positive weight (a refusal) is listed
    in ``nan_outputs`` and the result is not trusted.
    Outputs whose corners mix finite and infinite or NaN values, or whose
    value is NaN, are listed in ``nonfinite_mix`` (the interpolated value is
    then infinite or NaN, not a blend). An output the table does not hold
    raises ``KeyError``. A registered ``table.meta["lookup_check"]`` checks
    in-grid points, uniform flags and requested values. It returns reasons
    to distrust the result in ``checks_failed``.
    A requested boolean flag is not interpolated: where every touching corner holds the same
    value it is returned as that ``bool``; where they differ the value is
    ``None`` and the column is listed in ``bool_mix``, so a decision cannot
    come back as a truthy fraction.
    A NaN or infinite coordinate raises ``ValueError`` naming the axis. A
    point key that is neither a swept input nor a fixed input at its fixed
    value raises ``ValueError``: the table does not cover that input.
    """
    missing = [a for a in table.inputs if a not in point]
    if missing:
        raise KeyError(f"point lacks swept inputs {missing}")
    for k, v in point.items():
        if k in table.axes:
            continue
        if k not in table.fixed:
            raise ValueError(f"input {k!r} is neither swept nor fixed in this table")
        if not _same_value(v, table.fixed[k]):
            raise ValueError(f"input {k!r}={v!r} differs from the table's fixed value "
                             f"{table.fixed[k]!r}")
    outputs = list(dict.fromkeys(outputs or table.outputs))
    unknown = [c for c in outputs if c not in table.outputs and c not in table.flags]
    if unknown:
        raise KeyError(f"table has no output columns {unknown}")
    brackets = {}
    outside = []
    for a in table.inputs:
        x = _coord(point, a)
        vals = table.axes[a]
        i, w, clamped = _bracket(vals, x)
        if a in log_axes and 0 < w < 1:
            if vals[i] <= 0:
                raise ValueError(f"logarithmic axis {a!r} requires positive nodes")
            span = math.log1p((vals[i + 1] - vals[i]) / vals[i])
            w = math.log1p((x - vals[i]) / vals[i]) / span
        brackets[a] = (i, w)
        if clamped:
            outside.append(a)
    acc = {c: 0.0 for c in outputs}
    corners = []
    flag_vals: dict[str, dict] = {f: {} for f in table.flags}
    nan_outputs: list = []
    finite: dict[str, set] = {c: set() for c in outputs}
    bools: dict[str, set] = {c: set() for c in outputs}
    numeric: set = set()
    choices = []
    for a in table.inputs:
        i, w = brackets[a]
        if len(table.axes[a]) == 1:
            choices.append([(0, 1.0)])
        else:
            choices.append([(i, 1.0 - w), (i + 1, w)])
    for combo in itertools.product(*choices):
        weight = math.prod(w for _, w in combo)
        row = table.row_at([i for i, _ in combo])
        corners.append(table.inputs_of(row))
        if weight == 0.0:
            continue  # a point on a cell face or node takes only the touching corners
        for f in table.flags:
            v = row.get(f)
            flag_vals[f].setdefault(_flag_key(v), v)
        for c in outputs:
            raw = row.get(c)
            if _is_bool(raw):
                bools[c].add(bool(raw))
                continue
            numeric.add(c)
            v = _num(raw)
            if math.isnan(v) and c not in nan_outputs:
                nan_outputs.append(c)
            if not isinstance(raw, str):  # text columns (a governing-screen name) are not judged
                finite[c].add(math.isfinite(v))
            acc[c] += weight * v
    boundary = [f for f, s in flag_vals.items() if len(s) > 1]
    uniform = {f: next(iter(s.values())) for f, s in flag_vals.items() if len(s) == 1}
    bool_mix = []
    for c, s in bools.items():
        if not s:
            continue
        if len(s) > 1 or c in numeric:  # differing corners, or booleans mixed with numbers
            bool_mix.append(c)
            acc[c] = None
        else:
            acc[c] = next(iter(s))
    mixed = [c for c, s in finite.items()
             if c not in bool_mix and (len(s) > 1 or (s and math.isnan(acc[c])))]
    result = LookupResult(acc, outside, boundary, uniform, corners, nonfinite_mix=mixed,
                          nan_outputs=nan_outputs)
    result.bool_mix = bool_mix
    if result.trusted and any(0 < w < 1 for _, w in brackets.values()):
        # These pressure tables expose lookup directly. Evaluate between
        # nodes to keep sizing, capacity and the containment check consistent.
        cell = _pressure_cell(table)
        if cell is not None:
            result.apply_cell(cell(**table.fixed, **{a: _coord(point, a) for a in table.inputs}))
    hook = _lookup_check(table)
    if hook is not None and not outside:
        pt = {a: _coord(point, a) for a in table.inputs}
        result.checks_failed = list(hook(pt, {**uniform, **acc}))
    return result


def _pressure_cell(table: Table) -> Optional[Callable]:
    """Only known functions may be selected by a CSV sidecar."""
    function = table.meta.get("function")
    if function == "digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf":
        from .f101 import f101_cell

        return f101_cell
    if function == "digitalmodel.subsea.pipeline.pipeline_pressure.dnv_wall_thickness":
        from .wall_thickness import dnv_cell

        return dnv_cell
    if function == "digitalmodel.process_piping.b31_wall_thickness.compare_b31_wall_thickness":
        from .wall_thickness import b31_cell

        return b31_cell
    return None


def _lookup_check(table: Table) -> Optional[Callable]:
    """The table's own post-lookup check, if its meta names one in this package."""
    ref = table.meta.get("lookup_check")
    if ref is None:
        return None
    # The sidecar is data. It may select only a known validation function.
    if ref == "digitalmodel.lookup.free_span:lookup_check":
        from .free_span import lookup_check

        return lookup_check
    raise ValueError(f"unknown lookup_check {ref!r}")


def spread(
    table: Table,
    point: Mapping[str, float],
    output: str,
    *,
    ring: int = 1,
    hold: Sequence[str] = (),
) -> dict:
    """Minimum and maximum of ``output`` over the cells around ``point``.

    ``ring = 0`` uses the corners of the enclosing cell only; ``ring = 1``
    (default) adds one grid step on each side of that cell along every axis,
    so the band shows how much the result moves for a small change in any
    input. Axes named in ``hold`` are not widened: they use the grid node at
    the point when it lies on one, else the two bracketing nodes. NaN cells
    are counted, not hidden.
    """
    if isinstance(ring, bool) or not isinstance(ring, Integral) or ring < 0:
        raise ValueError("ring must be a non-negative integer")
    ranges = []
    for a in table.inputs:
        vals = table.axes[a]
        x = _coord(point, a)
        i, _w, _c = _bracket(vals, x)
        hi = i + (1 if len(vals) > 1 else 0)
        if a in hold:
            on_node = [k for k in (i, hi) if vals[k] == x]
            ranges.append(on_node[:1] or range(i, hi + 1))
            continue
        ranges.append(range(max(0, i - ring), min(len(vals) - 1, hi + ring) + 1))
    lo_v, hi_v = math.inf, -math.inf
    lo_at = hi_at = None
    n = n_nan = 0
    for idx in itertools.product(*ranges):
        row = table.row_at(idx)
        v = _num(row.get(output))
        n += 1
        if math.isnan(v):
            n_nan += 1
            continue
        if lo_at is None or v < lo_v:
            lo_v, lo_at = v, table.inputs_of(row)
        if hi_at is None or v > hi_v:
            hi_v, hi_at = v, table.inputs_of(row)
    centre = lookup(table, point, [output])
    return {
        "output": output,
        "value": centre.values[output],
        "min": lo_v if lo_at is not None else math.nan,
        "max": hi_v if hi_at is not None else math.nan,
        "min_at": lo_at,
        "max_at": hi_at,
        "cells": n,
        "nan_cells": n_nan,
        "outside_grid": centre.outside_grid,
        "flag_boundary": centre.flag_boundary,
        "nonfinite_mix": centre.nonfinite_mix,
        "checks_failed": centre.checks_failed,
        "bool_mix": centre.bool_mix,
    }


# ---------------------------------------------------------------------------
# Files
# ---------------------------------------------------------------------------
def _columns(table: Table) -> list[str]:
    cols = list(table.inputs) + [k for k in table.fixed if k not in table.inputs]
    for c in table.outputs + table.flags:
        if c not in cols:
            cols.append(c)
    for r in table:
        for c in r:
            if c not in cols:
                cols.append(c)
    return cols


def _meta_doc(table: Table) -> dict:
    return {
        "axes": table.axes,
        "outputs": table.outputs,
        "flags": table.flags,
        "fixed": table.fixed,
        "meta": table.meta,
    }


def save(table: Table, stem: str | Path) -> dict:
    """Write ``<stem>.csv`` and ``<stem>.meta.json``; ``<stem>.parquet`` if pyarrow imports.

    Returns the written paths keyed by format.
    """
    stem = Path(stem)
    stem.parent.mkdir(parents=True, exist_ok=True)
    cols = _columns(table)
    paths = {"csv": Path(f"{stem}.csv"), "meta": Path(f"{stem}.meta.json")}
    # Keep ordinary CSV columns readable. Tag ambiguous flags (e.g. "01")
    # with JSON types so that reloading never merges two distinct regimes.
    typed = [
        c for c in table.flags
        if any(isinstance(r.get(c), str) and not isinstance(_parse(r[c]), str) for r in table)
    ]
    with open(paths["csv"], "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=cols)
        w.writeheader()
        for r in table:
            row = {c: (repr(v) if isinstance(v, float) else v) for c, v in r.items()}
            for c in typed:
                row[c] = json.dumps(_flag_key(r.get(c)))
            w.writerow(row)
    paths["meta"].write_text(
        json.dumps({**_meta_doc(table), "typed_flags": typed}, indent=1, default=str) + "\n", encoding="utf-8"
    )
    try:
        import pyarrow as pa
        import pyarrow.parquet as pq
    except ImportError:
        return paths
    data = {c: [r.get(c) for r in table] for c in cols}
    pq.write_table(pa.table(data), Path(f"{stem}.parquet"))
    paths["parquet"] = Path(f"{stem}.parquet")
    return paths


def _parse(v: str) -> Any:
    if v in ("True", "False"):
        return v == "True"
    if v == "":
        return None
    try:
        return float(v)
    except ValueError:
        return v


def read_csv(path: str | Path) -> Table:
    """Read a table written by :func:`save` (needs the ``.meta.json`` sidecar)."""
    path = Path(path)
    doc = json.loads(path.with_suffix(".meta.json").read_text(encoding="utf-8"))
    with open(path, newline="", encoding="utf-8") as fh:
        typed = set(doc.get("typed_flags", ()))
        rows = [{k: json.loads(v) if k in typed else _parse(v) for k, v in r.items()}
                for r in csv.DictReader(fh)]
    return Table(
        rows,
        axes=doc["axes"],
        outputs=doc["outputs"],
        flags=doc["flags"],
        fixed=doc["fixed"],
        meta=doc["meta"],
    )

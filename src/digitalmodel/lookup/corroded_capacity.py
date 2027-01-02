"""Lookup table: remaining strength of a corroded pipe (pilot P14, module 27).

One cell calls four functions of :mod:`digitalmodel.asset_integrity` (the code
is called, not re-implemented) for one isolated longitudinal metal-loss defect
under internal pressure:

* ``corroded_pipe.b31g_original``: original ASME B31G failure pressure;
* ``corroded_pipe.modified_b31g``: Modified B31G (0.85 dL) failure pressure;
* ``dnv_rp_f101.dnv_f101_single_defect``: DNV-RP-F101 Part B capacity;
* ``dnv_rp_f101.dnv_f101_psf``: DNV-RP-F101 Part A allowable pressure for the
  low, normal and high safety classes (2010 tables, relative depth sizing,
  StD[d/t] = 0.08), as three columns of the same cell.

The axes are, in grid order (the most non-linear first, because refinement
takes tied candidates in axis order):

* ``d_t``: relative defect depth d/t, 0 to 1 (through-wall), plus probes at
  the validity edges (0.80, 0.85), the 0.999 clip and the Part A depth limits;
* ``L_ratio``: L / sqrt(D t), 19 nodes from 0.05 to 50, plus probes on each
  side of z = L^2/(D t) = 20 (original B31G) and z = 50 (Modified B31G);
* ``D_t``: D/t, 12 nodes from 5 to 150;
* ``D_in``: outside diameter, 4.5, 24 and 48 in;
* ``smys_psi``: SMYS of the eight API 5L grades the module tabulates
  (X42 to X80). The DNV columns use the SMTS of the same grade. This axis is a
  category: read it at its nodes only.

``t = D/(D/t)``, ``d = (d/t) t`` and ``L = (L/sqrt(D t)) sqrt(D t)``. Inches
and psi throughout, as in the module.

Every ratio column (``*_rsf``, ``dnva_normal_ratio``) depends only on d/t and
L/sqrt(D t), so refinement adds nodes on those two axes only. The pressures
are the ratio times the intact pressure of the method (``2 S t/D`` for B31G,
``2 t f_u/(D - t)`` for DNV). :func:`build_ratio_table` refines the ratios
densely on those two axes alone; interpolate ratios there.
"""

from __future__ import annotations

import math
import sys
from typing import Optional, Sequence

import numpy as np

from digitalmodel.asset_integrity import corroded_pipe as cp
from digitalmodel.asset_integrity import dnv_rp_f101 as f101
from digitalmodel.lookup.invariants import Monotone, RowRule
from digitalmodel.lookup.table import Table, sweep

__all__ = [
    "GRADES",
    "METHODS",
    "KNOWN_CAUSES",
    "THROUGH_WALL",
    "axes",
    "build_ratio_table",
    "build_table",
    "cell",
    "invariants",
    "run_range_probes",
    "tool_check",
]

#: Grades the module tabulates (SMYS for B31G, PSL2 SMTS for DNV), psi.
GRADES = {g: (cp.SMYS_PSI[g], f101.SMTS_PSI[g]) for g in cp.SMYS_PSI}
_GRADE_BY_SMYS = {smys: g for g, (smys, _) in GRADES.items()}

EDITION = "2010"
MEASUREMENT = "relative"
STD_REL_DEPTH = 0.08
SAFETY_CLASSES = ("low", "normal", "high")
B31G_SAFETY_FACTOR = cp.ASME_B318_CLASS1_SAFETY_FACTOR  # 1.39, module default

#: A pressure is "zero" when it is not above this fraction of the intact pressure.
ZERO_FRACTION = 1e-9
#: Probe offset beyond a limit: below the sweep's min_step * span, above the
#: module's 1e-9 relative tolerance on the validity limits.
PROBE = 5e-9
MIN_STEP = 1e-8

#: Pressure columns, per method, with the intact pressure each is compared to.
METHODS = {
    "b31g": ("b31g_pf_psi", "b31g_intact_psi"),
    "mb31g": ("mb31g_pf_psi", "mb31g_intact_psi"),
    "dnvb": ("dnvb_cap_psi", "dnvb_intact_psi"),
    "dnva_low": ("dnva_low_psi", "dnvb_intact_psi"),
    "dnva_normal": ("dnva_normal_psi", "dnvb_intact_psi"),
    "dnva_high": ("dnva_high_psi", "dnvb_intact_psi"),
}
RATIOS = ("b31g_rsf", "mb31g_rsf", "dnvb_rsf", "dnva_normal_ratio")

#: Flags that drive refinement (all sit at fixed d/t or L/sqrt(Dt) values).
SWEEP_FLAGS = ("b31g_flagged", "dnv_flagged", "b31g_long", "mb31g_long")
#: Report these boundaries to lookup without refining categorical or endpoint jumps.
EXTRA_FLAGS = (
    "grade", "through_wall",
    "dnva_limit_low", "dnva_limit_normal", "dnva_limit_high",
    "b31g_refused", "mb31g_refused", "dnvb_refused", "dnva_refused",
)


def _grade(smys_psi: float) -> str:
    g = _GRADE_BY_SMYS.get(_real("smys_psi", smys_psi))
    if g is None:
        raise ValueError(
            f"smys_psi={smys_psi!r} is not a tabulated grade: {sorted(_GRADE_BY_SMYS)}")
    return g


def _real(name: str, x) -> float:
    """``x`` as a float when it is a real number: int, float or a NumPy real scalar.

    The same types the module functions accept (``_is_finite_number`` in
    ``corroded_pipe`` and ``dnv_rp_f101``). Booleans (Python or NumPy), text,
    ``Decimal``, arrays, complex numbers and NumPy ``timedelta64`` or
    ``datetime64`` (``timedelta64`` subclasses ``np.signedinteger``) are refused
    rather than converted. An int too large for a float also raises ValueError.
    """
    if (isinstance(x, (bool, np.bool_, np.timedelta64, np.datetime64))
            or isinstance(x, np.complexfloating)
            or not isinstance(x, (int, float, np.integer, np.floating))):
        raise ValueError(f"{name} must be a real number, got {type(x).__name__} {x!r}")
    try:
        value = float(x)
        # Wider NumPy scalars can round onto a valid endpoint or grade.
        if isinstance(x, np.longdouble) and x != value:
            if (name == "smys_psi" or value == 0 or (name == "d_t" and value == 1)
                    or (name == "pipe_temperature_c" and value == f101.DERATING_START_C
                        and x > value)):
                raise ValueError(f"{name} loses precision at a limit")
            if name == "L_ratio":
                for limit in (20, 50):
                    if value == math.sqrt(limit) and x > np.sqrt(np.longdouble(limit)):
                        return math.nextafter(value, math.inf)
        return value
    except OverflowError as e:
        raise ValueError(f"{name} is too large for a float, got {x!r}") from e


def _finite_positive(name: str, x) -> float:
    v = _real(name, x)
    if not math.isfinite(v) or v <= 0.0:
        raise ValueError(f"{name} must be finite and positive, got {x!r}")
    return v


def _count(name, x, minimum):
    if (isinstance(x, (bool, np.timedelta64)) or not isinstance(x, (int, np.integer))
            or not minimum <= int(x) <= sys.maxsize):
        raise ValueError(f"{name} must be an integer from {minimum} to {sys.maxsize}")
    return int(x)


def _length_parameter(D, t, L):
    product = D * t
    if not 0 < product < math.inf:
        raise ValueError("D and t must give a finite, positive D*t")
    z = L * L / product
    if not math.isfinite(z) or (L and z == 0):
        raise ValueError("L and D*t must give a representable L²/(D*t)")
    return z


def cell(d_t: float, L_ratio: float, D_t: float, D_in: float, smys_psi: float) -> dict:
    """One cell: the four module functions at normalised inputs (in, psi).

    A function that refuses the inputs (``ValueError``) gives NaN pressures and
    sets its ``*_refused`` flag; the other functions are still evaluated.
    """
    v = _real("d_t", d_t)
    if not math.isfinite(v) or not 0.0 <= v <= 1.0:
        raise ValueError(f"d_t must be finite and in [0, 1], got {d_t!r}")
    d_t = v
    L_ratio = _finite_positive("L_ratio", L_ratio)
    D_t = _finite_positive("D_t", D_t)
    D = _finite_positive("D_in", D_in)
    if D_t <= 1.0:
        raise ValueError(f"D_t must be above 1 (t < D), got {D_t!r}")
    grade = _grade(smys_psi)
    smys, smts = GRADES[grade]
    t = D / D_t
    d = min(d_t * t, t)
    L = L_ratio * math.sqrt(D * t)
    if L == 0 or (d_t and d == 0):
        raise ValueError("L_ratio or d_t produced an unrepresentable dimension")
    z = _length_parameter(D, t, L)
    if not math.isclose(z, L_ratio * L_ratio, rel_tol=1e-12):
        raise ValueError("D_in and D_t cannot preserve L_ratio")
    # Round-tripping the normalised length can put the solver on the wrong
    # side of a branch. Nudge only when its physical z disagrees with the input.
    for limit in (20.0, 50.0):
        long = L_ratio > math.sqrt(limit)
        if (z > limit) != long:
            L = math.nextafter(math.sqrt(limit * (D * t)), math.inf if long else 0.0)
            z = _length_parameter(D, t, L)
            if (z > limit) != long:
                raise ValueError("L_ratio cannot resolve the length limit")
    nan = math.nan
    row = {"grade": grade, "smts_psi": smts, "t_in": t, "d_in": d, "L_in": L, "z": z}

    row["through_wall"] = d_t == 1.0
    for key, fn in (("b31g", cp.b31g_original), ("mb31g", cp.modified_b31g)):
        try:
            r = fn(D, t, d, L, smys)
        except ValueError:
            row.update({f"{key}_pf_psi": nan, f"{key}_intact_psi": nan, f"{key}_rsf": nan,
                        f"{key}_refused": True, f"{key}_flags": "refused"})
            continue
        row.update({
            f"{key}_pf_psi": r.failure_pressure_psi,
            f"{key}_intact_psi": r.intact_pressure_psi,
            f"{key}_rsf": r.rsf,
            f"{key}_refused": False,
            f"{key}_flags": "|".join(r.applicability.flags),
        })
    row["b31g_flagged"] = bool(row["b31g_flags"]) and row["b31g_flags"] != "refused"
    row["b31g_long"] = z > 20.0
    row["mb31g_long"] = z > 50.0

    try:
        rb = f101.dnv_f101_single_defect(D, t, d, L, smts)
        row.update({
            "dnvb_cap_psi": rb.capacity_pressure_psi,
            "dnvb_intact_psi": rb.intact_pressure_psi,
            "dnvb_rsf": rb.capacity_pressure_psi / rb.intact_pressure_psi,
            "dnvb_Q": rb.Q,
            "dnvb_refused": False,
            "dnvb_flags": "|".join(rb.applicability.flags),
        })
    except ValueError:
        row.update({"dnvb_cap_psi": nan, "dnvb_intact_psi": nan,
                    "dnvb_rsf": nan, "dnvb_Q": nan, "dnvb_refused": True,
                    "dnvb_flags": "refused"})
    row["dnv_flagged"] = bool(row["dnvb_flags"]) and row["dnvb_flags"] != "refused"

    refused_a = False
    for sc in SAFETY_CLASSES:
        try:
            ra = f101.dnv_f101_psf(
                D, t, d, L, smts, std_rel_depth=STD_REL_DEPTH, edition=EDITION,
                safety_class=sc, measurement_method=MEASUREMENT)
        except ValueError:
            refused_a = True
            row.update({f"dnva_{sc}_psi": nan, f"dnva_limit_{sc}": False})
            continue
        row[f"dnva_{sc}_psi"] = ra.allowable_pressure_psi
        row[f"dnva_limit_{sc}"] = f101.DNV_F101_FACTORED_DEPTH_FLAG in ra.applicability.flags
    row["dnva_refused"] = refused_a
    intact = row["dnvb_intact_psi"]
    row["dnva_normal_ratio"] = row["dnva_normal_psi"] / intact if intact > 0 else nan
    return row


# ---------------------------------------------------------------------------
# Axes
# ---------------------------------------------------------------------------
def part_a_depth_limits() -> dict:
    """d/t at which gamma_d (d/t + epsilon_d StD) = 1, per safety class."""
    eps = f101.epsilon_d_fractile(STD_REL_DEPTH)
    return {
        sc: 1.0 / f101.gamma_d_factor(STD_REL_DEPTH, sc, edition=EDITION) - eps * STD_REL_DEPTH
        for sc in SAFETY_CLASSES
    }


def depth_axis(n: int = 21) -> list:
    """Include both endpoints in ``n`` equally spaced nodes, then add probes."""
    n = _count("n", n, 2)
    if n > 10**12 + 1:
        raise ValueError("n exceeds the depth axis resolution of 12 decimal places")
    vals = [round(i / (n - 1), 12) for i in range(n)]
    vals += [0.80 * (1.0 + PROBE), 0.85 * (1.0 + PROBE), 0.999]
    vals += list(part_a_depth_limits().values())
    return sorted(set(vals))


LENGTH_NODES = (0.05, 0.1, 0.2, 0.3, 0.5, 0.7, 1.0, 1.5, 2.0, 3.0, 4.0, 5.0, 6.0, 8.0,
                10.0, 15.0, 20.0, 30.0, 50.0)
SLENDERNESS_NODES = (5.0, 7.5, 10.0, 15.0, 20.0, 25.0, 30.0, 40.0, 50.0, 70.0, 100.0, 150.0)


def length_axis() -> list:
    """L/sqrt(D t) from 0.05 to 50 (roughly log spaced), plus probes at z = 20 and 50."""
    vals = list(LENGTH_NODES)
    for z in (20.0, 50.0):
        r = math.sqrt(z)
        vals += [r * (1.0 - PROBE), r * (1.0 + PROBE)]
    return sorted(set(vals))


def slenderness_axis() -> list:
    """D/t from 5 to 150 (roughly log spaced)."""
    return list(SLENDERNESS_NODES)


def axes() -> dict:
    return {
        "d_t": depth_axis(),
        "L_ratio": length_axis(),
        "D_t": slenderness_axis(),
        "D_in": [4.5, 24.0, 48.0],
        "smys_psi": sorted(s for s, _ in GRADES.values()),
    }


def build_table(
    d_t: Optional[Sequence[float]] = None,
    L_ratio: Optional[Sequence[float]] = None,
    D_t: Optional[Sequence[float]] = None,
    D_in: Optional[Sequence[float]] = None,
    smys_psi: Optional[Sequence[float]] = None,
    *,
    refine: bool = True,
    max_cells: int = 400_000,
    ratio_tol: float = 0.02,
    max_passes: int = 8,
) -> Table:
    """Sweep the four methods (the published build sets max_cells=600_000).

    Refinement inserts a midpoint where a ratio column changes by more than
    ``ratio_tol`` between neighbours or a :data:`SWEEP_FLAGS` flag flips.
    """
    base = axes()
    given = {"d_t": d_t, "L_ratio": L_ratio, "D_t": D_t, "D_in": D_in, "smys_psi": smys_psi}
    grid = base
    for name, values in given.items():
        if values is not None:
            if (isinstance(values, (str, bytes, bytearray, memoryview))
                    or not isinstance(values, (Sequence, np.ndarray))):
                raise ValueError(f"{name} must be a sequence of numbers")
            if isinstance(values, np.ndarray) and values.ndim != 1:
                raise ValueError(f"{name} must be a one-dimensional axis")
            grid[name] = [_real(name, x) for x in values]
            if not grid[name]:
                raise ValueError(f"{name} cannot be empty")
    if not isinstance(refine, (bool, np.bool_)):
        raise ValueError("refine must be boolean")
    max_cells = _count("max_cells", max_cells, 1)
    max_passes = _count("max_passes", max_passes, 0)
    ratio_tol = _real("ratio_tol", ratio_tol)
    if not math.isfinite(ratio_tol) or ratio_tol < 0:
        raise ValueError("ratio_tol must be finite and non-negative")
    table = sweep(
        cell,
        grid,
        flags=SWEEP_FLAGS,
        refine_tol={c: ratio_tol for c in RATIOS},
        refine=refine,
        axis_scale={"L_ratio": "log", "D_t": "log"},
        max_cells=max_cells,
        max_passes=max_passes,
        min_step=MIN_STEP,
    )
    text = {"grade", "b31g_flags", "mb31g_flags", "dnvb_flags"}
    table.flags = list(SWEEP_FLAGS) + list(EXTRA_FLAGS)
    table.outputs = [c for c in table.outputs if c not in text and c not in table.flags]
    table.meta.update({
        "functions": [
            "digitalmodel.asset_integrity.corroded_pipe.b31g_original",
            "digitalmodel.asset_integrity.corroded_pipe.modified_b31g",
            "digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_single_defect",
            "digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf",
        ],
        "grades": {g: {"smys_psi": s, "smts_psi": u} for g, (s, u) in GRADES.items()},
        "part_a": {"edition": EDITION, "measurement_method": MEASUREMENT,
                   "std_rel_depth": STD_REL_DEPTH, "safety_classes": list(SAFETY_CLASSES),
                   "depth_limits_d_t": part_a_depth_limits()},
        "part_b_total_usage_factor": f101.PART_B_MODELLING_FACTOR
        * f101.PART_B_DEFAULT_OPERATIONAL_FACTOR,
        "b31g_safety_factor": B31G_SAFETY_FACTOR,
        "ratio_tol": ratio_tol,
    })
    return table


#: The slice that the dense ratio table is built on (any slice gives the same ratios).
RATIO_SLICE = {"D_t": 20.0, "D_in": 24.0, "smys_psi": 65_000.0}


def build_ratio_table(*, max_cells: int = 40_000, ratio_tol: float = 0.002,
                      max_passes: int = 12) -> Table:
    """Dense table of the ratio columns on d/t and L/sqrt(D t) only.

    The ratios do not depend on D/t, D or grade (the full table checks this in
    every cell), so this table is the one to interpolate them in. Multiply a
    ratio by the method's intact pressure for a pressure.
    """
    one = {k: [v] for k, v in RATIO_SLICE.items()}
    return build_table(max_cells=max_cells, ratio_tol=ratio_tol, max_passes=max_passes, **one)


# ---------------------------------------------------------------------------
# Unusual inputs, sent to the module functions directly
# ---------------------------------------------------------------------------
_FUNCS = {
    "b31g": lambda D, t, d, L, s: cp.b31g_original(D, t, d, L, s),
    "mb31g": lambda D, t, d, L, s: cp.modified_b31g(D, t, d, L, s),
    "dnvb": lambda D, t, d, L, s: f101.dnv_f101_single_defect(D, t, d, L, s),
    "dnva": lambda D, t, d, L, s: f101.dnv_f101_psf(
        D, t, d, L, s, std_rel_depth=STD_REL_DEPTH, edition=EDITION,
        safety_class="normal", measurement_method=MEASUREMENT),
}
_OK = (24.0, 0.5, 0.2, 6.0)  # D, t, d, L in inches


def _pressure(res) -> float:
    if hasattr(res, "failure_pressure_psi"):
        return res.failure_pressure_psi
    if res.method == "DNV-F101-PSF":
        return res.allowable_pressure_psi
    return res.capacity_pressure_psi


def range_probes() -> list:
    """(name, D, t, d, L, strength, expected) for every method.

    ``expected`` is "refuse" (ValueError) or "accept", or a dict of those per
    method key of ``_FUNCS``. Strength is SMYS for B31G and SMTS for DNV, X65
    unless the probe changes it.
    """
    nan, inf = math.nan, math.inf
    D, t, d, L = _OK
    return [
        ("reference", D, t, d, L, None, "accept"),
        ("D NaN", nan, t, d, L, None, "refuse"),
        ("D infinite", inf, t, d, L, None, "refuse"),
        ("D True", True, t, d, L, None, "refuse"),
        ("t zero", D, 0.0, 0.0, L, None, "refuse"),
        ("t equal to D", D, D, d, L, None, "refuse"),
        ("t NaN", D, nan, d, L, None, "refuse"),
        ("d NaN", D, t, nan, L, None, "refuse"),
        ("d negative", D, t, -0.01, L, None, "refuse"),
        ("d above t", D, t, 0.51, L, None, "refuse"),
        ("d True", D, t, True, L, None, "refuse"),
        ("L NaN", D, t, d, nan, None, "refuse"),
        ("L infinite", D, t, d, inf, None, "refuse"),
        ("L negative", D, t, d, -1.0, None, "refuse"),
        ("L zero, d positive", D, t, d, 0.0, None, "refuse"),
        ("L zero, d zero", D, t, 0.0, 0.0, None, "accept"),
        ("L 1e6 in", D, t, d, 1e6, None, "accept"),
        ("strength NaN", D, t, d, L, nan, "refuse"),
        ("strength zero", D, t, d, L, 0.0, "refuse"),
        ("strength negative", D, t, d, L, -65_000.0, "refuse"),
        ("strength True", D, t, d, L, True, "refuse"),
        # F101 refuses 2t >= D (#6250); corroded_pipe refuses D - 2t <= 0 (no bore).
        ("D/t 1.01", D, D / 1.01, 0.5 * D / 1.01, L, None,
         {"b31g": "refuse", "mb31g": "refuse", "dnvb": "refuse", "dnva": "refuse"}),
    ]


def numpy_probe() -> dict:
    """Largest relative difference between NumPy-typed and float inputs, per method."""
    import numpy as np

    out = {}
    for key, fn in _FUNCS.items():
        s = GRADES["X65"][0 if key.endswith("b31g") else 1]
        ref = _pressure(fn(24.0, 0.5, 0.25, 6.0, s))
        worst = 0.0
        for typ in (np.int32, np.int64, np.float32, np.float64):
            args = (typ(24), typ(0.5) if typ not in (np.int32, np.int64) else 0.5,
                    typ(0.25) if typ not in (np.int32, np.int64) else 0.25, typ(6), typ(s))
            got = _pressure(fn(*args))
            worst = max(worst, abs(got / ref - 1.0))
        out[key] = worst
    return out


def run_range_probes() -> list:
    """Run :func:`range_probes` through every method; one row per probe and method."""
    rows = []
    for name, D, t, d, L, strength, expect in range_probes():
        for key, fn in _FUNCS.items():
            expected = expect[key] if isinstance(expect, dict) else expect
            s = strength
            if s is None:
                s = GRADES["X65"][0 if key.endswith("b31g") else 1]
            try:
                res = fn(D, t, d, L, s)
                got, value = "accept", _pressure(res)
                flags = list(res.applicability.flags)
            except ValueError as exc:
                got, value, flags = "refuse", None, [str(exc)[:80]]
            rows.append({"probe": name, "method": key, "expected": expected, "got": got,
                         "pressure_psi": value, "flags": flags})
    return rows


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
THROUGH_WALL = "through-wall defect gives zero or a refusal"
ZERO_DEPTH = "zero-depth defect gives the intact pressure"

#: Invariant breaks found on main, with the issue that records each cause.
#: B31G and Modified B31G at d = t (#6406) were fixed on main by #6571, so a
#: break there now fails the tests.
KNOWN_CAUSES = {
    f"{THROUGH_WALL}: dnvb_cap_psi": 6035,  # Part B clamps d/t at 0.999
}


def _refused(row, key: str) -> bool:
    return bool(row.get(f"{key.split('_')[0]}_refused"))


def _finite_or_refused(key, col):
    def rule(row):
        return _refused(row, key) or math.isfinite(row[col])
    return rule


def gamma_m(safety_class: str) -> float:
    """Part A model factor of the table's edition and sizing method."""
    return f101.gamma_m_factor(safety_class, MEASUREMENT, edition=EDITION)


def _not_above_intact(key, col, intact):
    """B31G and Part B: not above intact; Part A: not above gamma_m x intact."""
    factor = gamma_m(key.split("_", 1)[1]) if key.startswith("dnva") else 1.0

    def rule(row):
        if _refused(row, key):
            return True
        return row[col] <= factor * row[intact] * (1.0 + 1e-12)
    return rule


def _non_negative(col):
    def rule(row):
        return not (row[col] < 0.0)
    return rule


def _zero_depth_intact(key, col, intact):
    def rule(row):
        if row["d_t"] != 0.0 or _refused(row, key):
            return True
        return abs(row[col] - row[intact]) <= 1e-12 * row[intact]
    return rule


def _through_wall(key, col, intact):
    def rule(row):
        if row["d_t"] != 1.0:
            return True
        return _refused(row, key) or row[col] <= ZERO_FRACTION * row[intact]
    return rule


def _class_order(row) -> bool:
    lo, no, hi = row["dnva_low_psi"], row["dnva_normal_psi"], row["dnva_high_psi"]
    if row["dnva_refused"]:
        return all(math.isnan(x) for x in (lo, no, hi))
    return hi <= no * (1 + 1e-12) and no <= lo * (1 + 1e-12)


def _flag_matches(row) -> bool:
    if not all(isinstance(row[k], (bool, np.bool_)) for k in (*SWEEP_FLAGS, *EXTRA_FLAGS)
               if k != "grade"):
        return False
    try:
        depth = _real("d_in", row["d_in"]) / _finite_positive("t_in", row["t_in"])
    except ValueError:
        return False
    if not 0 <= depth <= 1 or row["through_wall"] != (depth == 1):
        return False
    b = depth > 0.80 and not math.isclose(depth, 0.80, rel_tol=1e-9)
    n = depth > 0.85 and not math.isclose(depth, 0.85, rel_tol=1e-9)
    return (row["b31g_flagged"] == (b and not row["b31g_refused"])
            and row["dnv_flagged"] == (n and not row["dnvb_refused"]))


def _ratios_match(row) -> bool:
    for ratio in RATIOS:
        key = ratio.rsplit("_", 1)[0]
        pressure, intact = METHODS[key]
        if _refused(row, key) or (key == "dnva_normal" and row["dnvb_refused"]):
            continue
        try:
            value = _real(ratio, row[ratio])
        except ValueError:
            return False
        if not (row[intact] > 0 and math.isclose(
                value, row[pressure] / row[intact], rel_tol=1e-12)):
            return False
    return True


def invariants(with_axes: bool = True) -> list:
    """Declared invariants of every cell (and of neighbouring cells on each axis)."""
    out = []
    for key, (col, intact) in METHODS.items():
        out += [
            RowRule(f"{col} finite unless refused", _finite_or_refused(key, col)),
            RowRule(f"{col} not negative", _non_negative(col)),
            RowRule(f"{col} not above intact", _not_above_intact(key, col, intact),
                    lambda r, c=col, i=intact: f"{r[c]:.6g} > {r[i]:.6g}"),
            RowRule(f"{THROUGH_WALL}: {col}", _through_wall(key, col, intact),
                    lambda r, c=col, i=intact: f"{r[c]:.6g} psi at d = t "
                    f"({r[c] / r[i]:.4g} of intact)"),
        ]
        if not key.startswith("dnva"):
            out.append(RowRule(f"{ZERO_DEPTH}: {col}", _zero_depth_intact(key, col, intact),
                               lambda r, c=col, i=intact: f"{r[c]:.17g} vs {r[i]:.17g}"))
    out += [
        RowRule("Part A allowable: high <= normal <= low safety class", _class_order),
        RowRule("ratios agree with pressure divided by intact pressure", _ratios_match),
        RowRule("validity flags set beyond d/t 0.80 (B31G) and 0.85 (DNV) only", _flag_matches),
    ]
    if not isinstance(with_axes, (bool, np.bool_)):
        raise ValueError("with_axes must be boolean")
    if with_axes:
        for col, _ in METHODS.values():
            out += [
                Monotone(col, "d_t", name=f"{col} non-increasing in d/t (deeper)"),
                Monotone(col, "L_ratio", name=f"{col} non-increasing in L (longer)"),
                Monotone(col, "D_t", name=f"{col} non-increasing in D/t (thinner wall)"),
                Monotone(col, "smys_psi", "non_decreasing",
                         name=f"{col} non-decreasing in grade"),
            ]
        for col in RATIOS:
            for axis in ("D_in", "D_t", "smys_psi"):
                out += [
                    Monotone(col, axis, rel_tol=1e-12, abs_tol=1e-15,
                             name=f"{col} independent of {axis} (falls)"),
                    Monotone(col, axis, "non_decreasing", rel_tol=1e-12, abs_tol=1e-15,
                             name=f"{col} independent of {axis} (rises)"),
                ]
    return out


# ---------------------------------------------------------------------------
# Deckhand tool check
# ---------------------------------------------------------------------------
#: Deckhand ``corrosion_capacity`` result fields and the cell columns they port.
TOOL_FIELDS = {
    "capacity_pressure_psi": "dnvb_cap_psi",
    "intact_pressure_psi": "dnvb_intact_psi",
    "Q": "dnvb_Q",
}


def direct_dnvb(D: float, t: float, d: float, L: float, smts_psi: float,
                *, temperature_c: Optional[float] = None) -> dict:
    """``dnv_f101_single_defect`` at physical inputs (in, psi), as tool-check columns."""
    original_d, original_t = d, t
    D, t = _finite_positive("D", D), _finite_positive("t", t)
    d, L = _real("d", d), _real("L", L)
    if d == t and original_d > original_t:
        raise ValueError("d exceeds t")
    smts_psi = _finite_positive("smts_psi", smts_psi)
    _length_parameter(D, t, L)
    if temperature_c is not None:
        temperature_c = _real("pipe_temperature_c", temperature_c)
    r = f101.dnv_f101_single_defect(D, t, d, L, smts_psi, temperature_c=temperature_c)
    if not 0 < r.intact_pressure_psi < math.inf:
        raise ValueError("D, t and smts_psi must give a representable intact pressure")
    return {"dnvb_cap_psi": r.capacity_pressure_psi, "dnvb_intact_psi": r.intact_pressure_psi,
            "dnvb_Q": r.Q, "flags": list(r.applicability.flags)}


def tool_check(cases, rel: float = 1e-12) -> dict:
    """Compare captured Deckhand ``corrosion_capacity`` results with the module.

    Each case holds the tool ``args`` and either its ``result`` or its
    ``refused`` message. A refusal matches when the module flags the cell
    (outside its applicability) or refuses it too.
    """
    if not isinstance(cases, Sequence) or not cases:
        raise ValueError("cases must contain at least one capture")
    rel = _real("rel", rel)
    if not 0 <= rel < 1:
        raise ValueError("rel must be in [0, 1)")
    compared, mismatches, worst = 0, [], 0.0
    for c in cases:
        if not isinstance(c, dict) or not isinstance(c.get("args"), dict):
            raise ValueError("cases must contain capture dictionaries with args")
        a = c["args"]
        if not {"outside_diameter_in", "wall_thickness_in", "defect_depth_in",
                "defect_length_in", "smts_psi"} <= a.keys() or not c.get("name"):
            raise ValueError("each capture needs a name and the five pipe inputs")
        if "refused" in c:
            if "result" in c or not isinstance(c["refused"], str) or not c["refused"].strip():
                raise ValueError("expected only a refusal message")
        elif not isinstance(c.get("result"), dict):
            raise ValueError("expected a captured result or refusal")
        elif c.get("is_error") or c.get("error"):
            mismatches.append({"case": c["name"], "field": None, "detail": "tool error"})
            continue
        try:
            m = direct_dnvb(a["outside_diameter_in"], a["wall_thickness_in"],
                            a["defect_depth_in"], a["defect_length_in"], a["smts_psi"],
                            temperature_c=a.get("pipe_temperature_c"))
        except ValueError as exc:
            m = {"refused": str(exc)}
        if c.get("refused"):
            compared += 1
            if not ("refused" in m or m["flags"]):
                mismatches.append({"case": c["name"], "field": "refusal",
                                   "tool": c["refused"], "module": m})
            continue
        if "refused" in m:
            compared += 1
            mismatches.append({"case": c["name"], "field": "refusal", "tool": c["result"],
                               "module": m["refused"]})
            continue
        for field, col in TOOL_FIELDS.items():
            x, y = c["result"].get(field), m[col]
            try:
                x, y = _real(field, x), _real(col, y)
            except ValueError:
                diff = math.inf
            else:
                if math.isfinite(x) and math.isfinite(y):
                    diff = abs(x - y) / max(abs(x), abs(y)) if (x or y) else 0.0
                else:
                    diff = math.inf
            worst = max(worst, diff)
            compared += 1
            if diff > rel:
                mismatches.append({"case": c["name"], "field": field, "tool": x, "module": y})
    return {"cases": len(cases), "values_compared": compared, "mismatches": mismatches,
            "max_rel_difference": worst}

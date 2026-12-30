"""Lookup table, third module: the single-line grounded mooring catenary (pilot P14, #6135).

The table sweeps
:meth:`digitalmodel.subsea.mooring_analysis.catenary.CatenaryAnalyzer.solve_catenary`
and :meth:`~digitalmodel.subsea.mooring_analysis.catenary.CatenaryAnalyzer.calculate_stiffness`
(the code is called, not re-implemented) over

* submerged line weight ``weight_kg_m`` from 10 to 700 kg/m,
* axial stiffness ``ea_kn`` from 1e5 to 2e6 kN (polyester to chain),
* water depth ``depth_m`` (the vertical span, fairlead to seabed) from 50 to 2,000 m,
* horizontal tension ``h_kn`` from 10 to 10,000 kN (log spaced, refined),
* line length ``length_m`` from 200 to 6,000 m.

A cell whose suspended arc is longer than the line raises ``LiftOffError`` in the
module: the grounded catenary does not apply. Such a cell keeps NaN outputs and the
flag ``lifted_off``. Refinement adds horizontal tensions where the grounded fraction
or the fairlead angle bends, and where the line comes close to lift-off (the flag
``near_liftoff``: less than 5 % of the line on the seabed).

The anchor offset is the horizontal distance from anchor to fairlead,
``X = L - s + x``: the grounded length plus the suspended span. It is the module's
inextensible reach; the line stretch enters only the series horizontal stiffness.

The invariants are physical expectations of a grounded catenary:

1. the fairlead tension is at least the horizontal tension;
2. more offset never needs less tension: along every grid line in ``h_kn`` the anchor
   offset and the fairlead tension are non-decreasing;
3. a heavier line at the same horizontal tension carries more vertical load at the
   fairlead (``w s`` non-decreasing in weight) and hangs a shorter arc
   (``s = sqrt(z (z + 2 H / w))`` non-increasing in weight). Issue #6135 states this
   one the other way round ("a longer suspended length"); the closed form contradicts
   that wording, and :func:`issue_wording_counts` counts both directions;
4. an elastic line is never stiffer than an inextensible one: the series horizontal
   stiffness is not above the geometric (inextensible) stiffness, nor above EA / s.

Every valid cell must also be finite, keep a nonnegative grounded length and a span
no longer than its arc (``x <= s``).
"""

from __future__ import annotations

import math
import sys
from numbers import Integral, Real
from typing import Optional, Sequence

import numpy as np

from digitalmodel.lookup.invariants import Invariant, Monotone, NotAbove, RowRule
from digitalmodel.lookup.table import Table, sweep
from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer, LiftOffError
from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties

__all__ = [
    "OUTPUTS",
    "FLAGS",
    "NEAR_LIFTOFF_FRACTION",
    "catenary_cell",
    "weight_axis",
    "ea_axis",
    "depth_axis",
    "tension_axis",
    "length_axis",
    "build_table",
    "catenary_invariants",
    "issue_wording_counts",
]

G = 9.81  # m/s2, the module's value (CatenaryAnalyzer.g)
NEAR_LIFTOFF_FRACTION = 0.05
FLAGS = ("lifted_off", "near_liftoff")
OUTPUTS = (
    "fairlead_tension_kn",
    "vertical_tension_kn",
    "arc_length_m",
    "span_m",
    "anchor_offset_m",
    "grounded_length_m",
    "grounded_fraction",
    "fairlead_angle_deg",
    "k_geometric_kn_m",
    "k_elastic_kn_m",
    "k_horizontal_kn_m",
    "k_vertical_kn_m",
)
_NAN_ROW = {k: math.nan for k in OUTPUTS}


def _number(name, value, *, allow_zero=False):
    if isinstance(value, (bool, np.timedelta64)) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number")
    try:
        value = float(value)
    except (TypeError, OverflowError) as exc:
        raise ValueError(f"{name} is outside the numeric range") from exc
    if not math.isfinite(value) or value < 0 or (not allow_zero and value == 0):
        raise ValueError(f"{name} must be finite and {'nonnegative' if allow_zero else 'positive'}")
    return value


def _axis(name, values):
    # sweep converts to float, which would silently accept bools and numeric text.
    if isinstance(values, (str, bytes, bytearray)) or (isinstance(values, memoryview) and values.itemsize == 1):
        raise ValueError(f"{name} must be a numeric sequence")
    try:
        axis = [_number(name, v) for v in values]
    except TypeError as exc:
        raise ValueError(f"{name} must be a numeric sequence") from exc
    if not axis:
        raise ValueError(f"{name} must be nonempty")
    return axis


def catenary_cell(weight_kg_m: float, ea_kn: float, depth_m: float, h_kn: float,
                  length_m: float) -> dict:
    """Evaluate a cell with positive finite inputs and weight at least 1e-6 kN/m.

    The five axes define the default sweep. Custom points are allowed where
    the grounded solver can resolve the geometry and stiffness.
    """
    # Diameter and MBL do not enter the catenary or its stiffness.
    line = MooringLineProperties(
        LineType.CHAIN, length=_number("length_m", length_m), diameter=0.0, mbl=0.0,
        weight_water=_number("weight_kg_m", weight_kg_m), ea=_number("ea_kn", ea_kn),
    )
    analyzer = CatenaryAnalyzer(_number("depth_m", depth_m))
    h_kn = _number("h_kn", h_kn)
    w = line.weight_water * analyzer.g / 1000.0
    if not math.isfinite(w) or w < 1e-6:
        raise ValueError("weight_kg_m must give a finite weight of at least 1e-6 kN/m")
    try:
        res = analyzer.solve_catenary(line, h_kn)
        stiff = analyzer.calculate_stiffness(line, res)
    except LiftOffError as exc:
        # An overflowing squared arc can make even a sufficiently long line
        # appear too short. Only record a physical refusal for finite geometry.
        z = analyzer.water_depth
        if not math.isfinite(z * (z + 2 * (h_kn / w))):
            raise ValueError("depth_m and h_kn exceed the numeric range for arc length") from exc
        return {**_NAN_ROW, "status": "lift-off", "lifted_off": True, "near_liftoff": True}
    except ArithmeticError as exc:
        raise ValueError("catenary inputs exceed the numeric range") from exc
    # Independent reach from the arc, as in mooring_catenary. For very small
    # z/a the solver can lose the rise when forming 1 + z/a.
    a = res.catenary_parameter
    if not math.isclose(res.horizontal_distance, a * math.asinh(res.arc_length / a), rel_tol=1e-9):
        raise ValueError("depth_m is too small relative to h_kn and weight_kg_m to resolve span")
    grounded = res.grounded_length
    fraction = grounded / line.length
    at_limit = math.isclose(fraction, NEAR_LIFTOFF_FRACTION, rel_tol=1e-12)
    row = {
        "fairlead_tension_kn": res.fairlead_tension,
        "vertical_tension_kn": w * res.arc_length,
        "arc_length_m": res.arc_length,
        "span_m": res.horizontal_distance,
        "anchor_offset_m": grounded + res.horizontal_distance,
        "grounded_length_m": grounded,
        "grounded_fraction": fraction,
        "fairlead_angle_deg": res.fairlead_angle,
        "k_geometric_kn_m": stiff.geometric_stiffness,
        "k_elastic_kn_m": stiff.elastic_stiffness,
        "k_horizontal_kn_m": stiff.horizontal_stiffness,
        "k_vertical_kn_m": stiff.vertical_stiffness,
        "status": "ok",
        "lifted_off": False,
        "near_liftoff": bool(fraction < NEAR_LIFTOFF_FRACTION and not at_limit),
    }
    if not _finite_valid(row):
        raise ValueError("catenary outputs outside the numeric range")
    return row


def weight_axis() -> list:
    """Submerged weights 10, 30, 100, 300 and 700 kg/m (fibre rope to heavy chain)."""
    return [10.0, 30.0, 100.0, 300.0, 700.0]


def ea_axis() -> list:
    """Polyester, wire and chain orders of EA: 1e5, 5e5 and 2e6 kN."""
    return [1.0e5, 5.0e5, 2.0e6]


def depth_axis() -> list:
    """Water depths 50, 100, 300, 1,000 and 2,000 m."""
    return [50.0, 100.0, 300.0, 1000.0, 2000.0]


def tension_axis(n: int = 7) -> list:
    """``n`` log-spaced horizontal tensions from 10 to 10,000 kN."""
    if isinstance(n, (bool, np.timedelta64)) or not isinstance(n, Integral) or not 2 <= n <= sys.maxsize:
        raise ValueError("n must be an integer of at least two within the platform size limit")
    return [round(10 ** (1 + 3 * i / (n - 1)), 9) for i in range(n)]


def length_axis() -> list:
    """Line lengths 200, 500, 1,000, 2,000, 4,000 and 6,000 m."""
    return [200.0, 500.0, 1000.0, 2000.0, 4000.0, 6000.0]


def build_table(
    weight_kg_m: Optional[Sequence[float]] = None,
    ea_kn: Optional[Sequence[float]] = None,
    depth_m: Optional[Sequence[float]] = None,
    h_kn: Optional[Sequence[float]] = None,
    length_m: Optional[Sequence[float]] = None,
    *,
    refine: bool = True,
    max_cells: int = 60_000,
    fraction_tol: float = 0.1,
    angle_tol: float = 5.0,
) -> Table:
    """Sweep the grounded catenary (defaults: the full grid).

    Refinement inserts midpoints where neighbouring grounded fractions differ by more
    than ``fraction_tol``, fairlead angles by more than ``angle_tol`` degrees, or a
    flag flips, up to ``max_cells``. Tension and weight midpoints are geometric.
    """
    if not isinstance(refine, bool):
        raise ValueError("refine must be boolean")
    if (isinstance(max_cells, (bool, np.timedelta64)) or not isinstance(max_cells, Integral)
            or max_cells < 1):
        raise ValueError("max_cells must be a positive integer")
    fraction_tol = _number("fraction_tol", fraction_tol, allow_zero=True)
    angle_tol = _number("angle_tol", angle_tol, allow_zero=True)
    grid = {
        "weight_kg_m": _axis("weight_kg_m", weight_kg_m) if weight_kg_m is not None else weight_axis(),
        "ea_kn": _axis("ea_kn", ea_kn) if ea_kn is not None else ea_axis(),
        "depth_m": _axis("depth_m", depth_m) if depth_m is not None else depth_axis(),
        "h_kn": _axis("h_kn", h_kn) if h_kn is not None else tension_axis(),
        "length_m": _axis("length_m", length_m) if length_m is not None else length_axis(),
    }
    table = sweep(
        catenary_cell,
        grid,
        flags=FLAGS,
        refine_tol={"grounded_fraction": fraction_tol, "fairlead_angle_deg": angle_tol},
        refine=refine,
        axis_scale={"h_kn": "log", "weight_kg_m": "log", "ea_kn": "log"},
        max_cells=max_cells,
    )
    table.meta.update({
        "function": "digitalmodel.subsea.mooring_analysis.catenary.CatenaryAnalyzer"
                    ".solve_catenary and .calculate_stiffness",
        "gravity_m_s2": G,
        "near_liftoff_fraction": NEAR_LIFTOFF_FRACTION,
        "model": "inextensible grounded catenary, horizontal touchdown tangent; "
                 "EA enters the series horizontal stiffness only",
    })
    return table


# --------------------------------------------------------------------------- invariants


def _finite_valid(row) -> bool:
    if row["lifted_off"] is True:
        return (row["status"] == "lift-off" and row["near_liftoff"] is True
                and all(isinstance(row[k], float) and math.isnan(row[k]) for k in OUTPUTS))
    if row["lifted_off"] is not False or row["status"] != "ok":
        return False
    for key in OUTPUTS:
        value = row[key]
        if not isinstance(value, float) or not math.isfinite(value) or value < 0:
            return False
        if value == 0 and key not in ("grounded_length_m", "grounded_fraction"):
            return False
    return row["grounded_fraction"] <= 1 and row["fairlead_angle_deg"] <= 90


class _Grounded(Invariant):
    """Count only rows where the physical comparison applies."""

    def __init__(self, rule):
        self.rule = rule
        self.name = rule.name

    def evaluate(self, table):
        valid = Table((r for r in table if not r["lifted_off"]), axes=table.axes)
        return self.rule.evaluate(valid)


def _geometry_valid(row) -> bool:
    tol = 1e-9 * max(1.0, row["arc_length_m"])
    return row["grounded_length_m"] >= 0.0 and row["span_m"] <= row["arc_length_m"] + tol


def _describe_geometry(row) -> str:
    return (f"grounded {row['grounded_length_m']:.6g} m, span {row['span_m']:.6g} m, "
            f"arc {row['arc_length_m']:.6g} m")


def _elastic_not_stiffer(row) -> bool:
    k = row["k_horizontal_kn_m"]
    limit = min(row["k_geometric_kn_m"], row["k_elastic_kn_m"])
    return k <= limit * (1 + 1e-12)


def _describe_elastic(row) -> str:
    return (f"k_horizontal {row['k_horizontal_kn_m']:.6g} kN/m above min(k_geometric "
            f"{row['k_geometric_kn_m']:.6g}, EA/s {row['k_elastic_kn_m']:.6g}) kN/m")


def catenary_invariants() -> list:
    """The declared catenary invariants, in the order of the module docstring."""
    return [
        RowRule("outputs match status and physical bounds", _finite_valid),
        _Grounded(NotAbove("h_kn", "fairlead_tension_kn", name="fairlead tension at least H")),
        Monotone("anchor_offset_m", "h_kn", "non_decreasing", name="offset non-decreasing in H"),
        Monotone("fairlead_tension_kn", "h_kn", "non_decreasing",
                 name="fairlead tension non-decreasing in H"),
        Monotone("vertical_tension_kn", "weight_kg_m", "non_decreasing",
                 name="vertical load non-decreasing in weight"),
        Monotone("arc_length_m", "weight_kg_m", "non_increasing",
                 name="arc length non-increasing in weight"),
        _Grounded(RowRule("elastic not stiffer than inextensible",
                          _elastic_not_stiffer, _describe_elastic)),
        _Grounded(RowRule("grounded length and span consistent", _geometry_valid, _describe_geometry)),
    ]


def issue_wording_counts(table: Table) -> dict:
    """Count neighbour pairs along weight where the arc gets longer and where it gets shorter.

    Issue #6135 words invariant 3 as "a heavier line hangs a longer suspended length at
    the same horizontal tension". ``s**2 = z**2 + 2 z H / w`` falls as ``w`` rises, so on a
    correct module every valid pair is "shorter" and none is "longer".
    """
    longer = shorter = equal = 0
    for line in table.lines("weight_kg_m"):
        for i, j in zip(line, line[1:]):
            a, b = table[i]["arc_length_m"], table[j]["arc_length_m"]
            if math.isnan(a) or math.isnan(b):
                continue
            if b > a:
                longer += 1
            elif b < a:
                shorter += 1
            else:
                equal += 1
    return {"pairs_longer": longer, "pairs_shorter": shorter, "pairs_equal": equal}

"""Lookup tables: mudmat (shallow foundation) bearing capacity, P14 module 10.

Each cell calls :func:`digitalmodel.geotechnical.mudmat.mudmat_bearing_capacity`
(the function behind the Deckhand tool ``mudmat_bearing_capacity``) and repeats
no formula. That function is the Brinch Hansen (1970) general bearing-capacity
equation with shape, depth and load-inclination factors, Meyerhof's effective
area for moment, and a base-sliding check, for one uniform soil layer:

* ``undrained`` (clay, phi = 0, c = su), and
* ``drained`` (sand, or a c'-phi soil).

The module has no strength gradient (one uniform su per call), so the tables
have none either.

Loads are swept as ``V``, ``h = H / V`` and ``e = M / V``. Along the ``V`` axis
the three loads therefore rise in proportion; along ``h`` (or ``e``) at a fixed
``V`` only the horizontal load (or the moment) rises. The footprint is swept as
the width ``B`` and the aspect ratio ``L_B = L / B >= 1``, because the module
requires ``B <= L``.

Seven tables (see ``docs/lookup/mudmat/README.md``):

``clay_footprint``  undrained; B, L/B, embedment D, su; V 1,000 kN, no H or M.
``clay_loads_B``    undrained; B, L/B, su, V, h, e; moment eccentric across B.
``clay_loads_L``    as ``clay_loads_B`` with the eccentricity along L.
``sand_footprint``  drained, c' = 0; B, L/B, D, phi; V 1,000 kN, no H or M.
``sand_loads_B``    drained, c' = 0; B, L/B, phi, V, h, e; eccentric across B.
``sand_loads_L``    as ``sand_loads_B`` with the eccentricity along L.
``cphi_loads``      drained with c' > 0; phi (from 0), c', B, V, h.

Invariants on every cell and grid line (the owner's three, plus bookkeeping):

1. capacity does not fall as the footprint (B, L/B) or the soil strength
   (su, phi, c') rises;
2. capacity does not rise as the horizontal load (h) or the moment (e) rises;
3. utilisation V / capacity does not fall as the load rises (V axis);
4. capacity does not fall as the embedment D rises (an extra physical check;
   it breaks just above D = B', where Brinch Hansen's k falls from 1 to
   arctan(D/B'), see :func:`known_cause`);
5. sliding resistance does not fall as the footprint or the strength rises;
6. capacity, q_ult and sliding resistance are finite and not negative except
   where the base overturns (|e| >= B/2 across B or |e| >= L/2 along L, so
   that B' or L' is zero or less, which the module refuses), and utilisation
   = V / capacity.
"""

from __future__ import annotations

import math
import numbers
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.lookup.invariants import Monotone, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep

__all__ = [
    "GAMMA",
    "TABLES",
    "SPECS",
    "MAX_CELLS",
    "FLAGS",
    "cell",
    "build_table",
    "invariants",
    "known_cause",
    "lookup_capacity",
]

# Submerged unit weights held fixed (kN/m3): soft clay, medium sand, c'-phi soil.
GAMMA = {"undrained": 6.0, "drained": 10.0, "cphi": 8.0}
V_FOOTPRINT_KN = 1000.0
D_LOADS_M = 0.5

FLAGS = ("bearing_ok", "slides", "overturns", "deep_embedment", "inclination_floor")

# Axis values. B and L span the Deckhand tool limits (0.1 to 100 m; L above
# 100 m appears where B L/B > 100, which the module accepts and the tool does
# not); D 0 to 20 m, su 0.1 to 1,000 kPa and phi 1 to 45 deg are the tool limits.
_B_WIDE = [0.1, 0.25, 0.5, 1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0]
_LB_WIDE = [1.0, 1.5, 2.0, 3.0, 5.0, 10.0]
_D = [0.0, 0.1, 0.25, 0.5, 1.0, 2.0, 5.0, 10.0, 20.0]
_SU_WIDE = [0.1, 1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0, 200.0, 500.0, 1000.0]
_PHI_WIDE = [1.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 32.5, 35.0, 37.5, 40.0, 42.5, 45.0]
_B_LOADS = [1.0, 1.5, 2.0, 3.0, 5.0, 7.5, 10.0, 15.0, 20.0]
_LB_LOADS = [1.0, 2.0, 4.0]
_V = [10.0, 100.0, 1_000.0, 10_000.0, 100_000.0, 1_000_000.0]
_SU_LOADS = [5.0, 10.0, 20.0, 50.0, 100.0, 200.0]
_PHI_LOADS = [20.0, 25.0, 30.0, 32.5, 35.0, 37.5, 40.0]
_H_V = [0.0, 0.02, 0.05, 0.1, 0.15, 0.25, 0.35, 0.5, 0.75, 1.0]
_E = [0.0, 0.05, 0.1, 0.25, 0.5, 0.75, 1.0, 1.5, 2.5, 3.5, 5.0]

# Axis order matters for refinement: the sweep accepts tied candidates (every
# flag flip scores infinity) in axis order until the cell cap is reached, so
# the axes listed first are refined first: strength, then e and B (B' = B - 2e
# is the most non-linear input of the load tables), then h.
SPECS = {
    "clay_footprint": {
        "condition": "undrained",
        "axes": {"su": _SU_WIDE, "D": _D, "B": _B_WIDE, "L_B": _LB_WIDE},
        "fixed": {"V": V_FOOTPRINT_KN, "h": 0.0, "e": 0.0, "axis": "B"},
    },
    "clay_loads_B": {
        "condition": "undrained",
        "axes": {"su": _SU_LOADS, "e": _E, "B": _B_LOADS, "h": _H_V, "L_B": _LB_LOADS, "V": _V},
        "fixed": {"D": D_LOADS_M, "axis": "B"},
    },
    "clay_loads_L": {
        "condition": "undrained",
        "axes": {"su": _SU_LOADS, "e": _E, "B": _B_LOADS, "h": _H_V, "L_B": _LB_LOADS, "V": _V},
        "fixed": {"D": D_LOADS_M, "axis": "L"},
    },
    "sand_footprint": {
        "condition": "drained",
        "axes": {"phi": _PHI_WIDE, "D": _D, "B": _B_WIDE, "L_B": _LB_WIDE},
        "fixed": {"V": V_FOOTPRINT_KN, "h": 0.0, "e": 0.0, "c": 0.0, "axis": "B"},
    },
    "sand_loads_B": {
        "condition": "drained",
        "axes": {"phi": _PHI_LOADS, "e": _E, "B": _B_LOADS, "h": _H_V, "L_B": _LB_LOADS, "V": _V},
        "fixed": {"D": D_LOADS_M, "c": 0.0, "axis": "B"},
    },
    "sand_loads_L": {
        "condition": "drained",
        "axes": {"phi": _PHI_LOADS, "e": _E, "B": _B_LOADS, "h": _H_V, "L_B": _LB_LOADS, "V": _V},
        "fixed": {"D": D_LOADS_M, "c": 0.0, "axis": "L"},
    },
    "cphi_loads": {
        "condition": "drained",
        "axes": {"phi": [0.0, 0.1, 0.5, 1.0, 2.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0],
                 "h": [0.0, 0.02, 0.05, 0.1, 0.2, 0.35, 0.5, 0.75, 1.0],
                 "c": [1.0, 5.0, 20.0, 100.0], "B": [1.0, 5.0, 20.0],
                 "V": [100.0, 1_000.0, 10_000.0, 100_000.0]},
        "fixed": {"L_B": 2.0, "D": D_LOADS_M, "e": 0.0, "axis": "B"},
    },
}
TABLES = tuple(SPECS)
MAX_CELLS = {name: (60_000 if "footprint" in name or name == "cphi_loads" else 180_000)
             for name in TABLES}
LOG_AXES = ("B", "D", "su", "V", "h", "e", "c")

_OUTPUTS_NAN = {
    "vcap_kn": math.nan, "q_ult_kpa": math.nan, "sliding_kn": math.nan,
    "utilisation": math.nan, "sliding_utilisation": math.nan, "log10_vcap": math.nan,
    "b_eff_m": math.nan, "l_eff_m": math.nan, "Nc": math.nan, "Nq": math.nan,
    "Ngamma": math.nan, "sc": math.nan, "sq": math.nan, "sgamma": math.nan,
    "dc": math.nan, "dq": math.nan, "ic": math.nan, "iq": math.nan, "igamma": math.nan,
}


def _real(x, name: str = "value") -> float:
    """Plain float of a real number; anything else is refused with TypeError.

    Accepted: ``int``, ``float`` and the NumPy integer and floating scalars, and a
    0-d NumPy array holding one of these. Refused: ``bool`` and ``np.bool_`` (also
    wrapped in a 0-d array), arrays with one or more dimensions, object arrays,
    complex numbers, ``np.timedelta64`` and ``np.datetime64``, strings, ``Decimal``,
    ``None`` and any ``np.ma.MaskedArray`` (``np.ma.masked``, a masked element, a
    masked or unmasked 0-d masked array). A non-finite value is passed on (the callers refuse it).
    """
    if isinstance(x, np.ma.MaskedArray):
        # A masked (missing) value: .item() would drop the mask and give 0 or the
        # hidden data. Refuse every masked array, masked or not.
        raise TypeError(f"{name} must be a real number, got a masked array {x!r}")
    if isinstance(x, np.ndarray):
        if x.ndim != 0 or x.dtype == object:
            raise TypeError(f"{name} must be a real number, got an array {x!r}")
        x = x.item()  # 0-d: the Python scalar inside
    if (isinstance(x, (bool, np.bool_, np.timedelta64, np.datetime64))
            or not isinstance(x, numbers.Real)):
        raise TypeError(f"{name} must be a real number, got {x!r}")
    return float(x)


def _f(x) -> float:
    """Plain float of an axis or fixed value (see :func:`_real`)."""
    return _real(x)


def cell(
    *,
    condition: str,
    B: float,
    L_B: float,
    D: float,
    V: float,
    h: float,
    e: float,
    axis: str = "B",
    su: Optional[float] = None,
    phi: Optional[float] = None,
    c: float = 0.0,
    gamma: Optional[float] = None,
) -> dict:
    """One table cell: ``mudmat_bearing_capacity`` at B, L = B L/B, H = h V, M = e V.

    A base that overturns (the module refuses |e| >= B/2 across B or
    |e| >= L/2 along L, where B' = B - 2|e| or L' = L - 2|e| reaches zero) gives NaN outputs and
    ``overturns`` True. Any other refusal is raised.
    """
    B, L_B, D, V, h, e = _f(B), _f(L_B), _f(D), _f(V), _f(h), _f(e)
    if gamma is None:
        gamma = GAMMA[condition]
    kw = dict(
        width_b_m=B,
        length_l_m=B * L_B,
        embedment_depth_m=D,
        condition=condition,
        submerged_unit_weight_kn_m3=_f(gamma),
        vertical_load_kn=V,
        moment_knm=e * V,
        horizontal_load_kn=h * V,
        eccentricity_axis=axis,
    )
    if condition == "undrained":
        kw["undrained_shear_strength_kpa"] = _f(su)
    else:
        kw["friction_angle_deg"] = _f(phi)
        kw["effective_cohesion_kpa"] = _f(c)
    try:
        res = mudmat_bearing_capacity(**kw)
    except ValueError as exc:
        if "overturns" not in str(exc):
            raise
        return {**_OUTPUTS_NAN, "bearing_ok": False, "slides": False, "overturns": True,
                "deep_embedment": False, "inclination_floor": False}
    vcap = res.vertical_capacity_kn
    s, d, i = res.shape_factors, res.depth_factors, res.inclination_factors
    slides = any("slides" in n for n in res.notes)
    sliding = res.sliding_capacity_kn
    return {
        "vcap_kn": vcap,
        "q_ult_kpa": res.q_ult_kpa,
        "sliding_kn": sliding,
        "utilisation": V / vcap if vcap > 0 else math.inf,
        "sliding_utilisation": (h * V) / sliding if sliding > 0 else math.inf,
        "log10_vcap": math.log10(vcap) if vcap > 0 else math.nan,
        "b_eff_m": res.effective_width_m,
        "l_eff_m": res.effective_length_m,
        "Nc": res.Nc,
        "Nq": res.Nq,
        "Ngamma": res.Ngamma,
        "sc": s["sc"], "sq": s["sq"], "sgamma": s["sgamma"],
        "dc": d["dc"], "dq": d["dq"],
        "ic": i["ic"], "iq": i["iq"], "igamma": i["igamma"],
        "bearing_ok": vcap > 0 and V <= vcap,
        "slides": slides,
        "overturns": False,
        # D > B': the depth-factor rule changes here. Since #6073 the module
        # uses k = arctan(D/B') above D/B' = 1 (Brinch Hansen); before, k was 1.
        "deep_embedment": D > min(res.effective_width_m, res.effective_length_m),
        # A drained inclination factor reached its floor of zero.
        "inclination_floor": (not slides) and min(i.values()) == 0.0,
    }


def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    over = dict(overrides or {})
    unknown = set(over) - set(SPECS[name]["axes"])
    if unknown:
        raise ValueError(f"{sorted(unknown)} are not axes of {name}")
    return {a: list(over.get(a, v)) for a, v in SPECS[name]["axes"].items()}


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
    log_tol: float = 0.15,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where neighbouring log10(capacity) differ by
    more than ``log_tol`` (0.15 is a factor of 1.41) or a flag flips: the
    pass/fail boundary (V = capacity), sliding, overturning, the depth-factor
    change at D = B' and the floor of a drained inclination factor.
    """
    if name not in SPECS:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    spec = SPECS[name]
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    g = _grid(name, grid)
    fixed = {"condition": spec["condition"], **spec["fixed"]}
    fixed["gamma"] = GAMMA["cphi" if name == "cphi_loads" else spec["condition"]]
    table = sweep(cell, g, fixed, flags=FLAGS, refine_tol={"log10_vcap": log_tol},
                  refine=refine, axis_scale={a: "log" for a in LOG_AXES if a in g},
                  max_cells=max_cells)
    table.meta.update(
        {
            "table": name,
            "function": "digitalmodel.geotechnical.mudmat.mudmat_bearing_capacity",
            "units": {"B": "m", "L_B": "-", "D": "m", "su": "kPa", "phi": "deg",
                      "c": "kPa", "V": "kN", "h": "H/V", "e": "M/V, m", "gamma": "kN/m3",
                      "vcap_kn": "kN", "q_ult_kpa": "kPa", "sliding_kn": "kN"},
        }
    )
    return table


def _consistent(row) -> bool:
    if row["overturns"]:
        return all(math.isnan(row[k]) for k in ("vcap_kn", "utilisation"))
    vals = [row[k] for k in ("vcap_kn", "q_ult_kpa", "sliding_kn")]
    if not all(math.isfinite(v) and v >= 0 for v in vals):
        return False
    if row["vcap_kn"] == 0:
        return math.isinf(row["utilisation"])
    return abs(row["utilisation"] * row["vcap_kn"] - row["V"]) <= 1e-12 * row["V"]


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    axes = SPECS[name]["axes"]
    out = [RowRule("finite and utilisation = V / capacity", _consistent,
                   lambda r: f"vcap {r['vcap_kn']!r}, utilisation {r['utilisation']!r}")]
    for a in ("B", "L_B"):
        if a in axes:
            out.append(Monotone("vcap_kn", a, "non_decreasing", name=f"capacity non-decreasing in {a}"))
            out.append(Monotone("sliding_kn", a, "non_decreasing", name=f"sliding non-decreasing in {a}"))
    for a in ("su", "phi", "c"):
        if a in axes:
            out.append(Monotone("vcap_kn", a, "non_decreasing", name=f"capacity non-decreasing in {a}"))
            out.append(Monotone("sliding_kn", a, "non_decreasing", name=f"sliding non-decreasing in {a}"))
    if "D" in axes:
        out.append(Monotone("vcap_kn", "D", "non_decreasing", name="capacity non-decreasing in D"))
    for a in ("h", "e"):
        if a in axes:
            out.append(Monotone("vcap_kn", a, "non_increasing", name=f"capacity non-increasing in {a}"))
    if "V" in axes:
        out.append(Monotone("utilisation", "V", "non_decreasing",
                            name="utilisation non-decreasing in V"))
    return out


def _hansen_k(ratio: float) -> float:
    """Brinch Hansen's depth-factor k at D/B' = ``ratio`` (as on main since #6073)."""
    return ratio if ratio <= 1.0 else math.atan(ratio)


def known_cause(table: Table, violation) -> Optional[str]:
    """The known cause of an invariant break, or None if it is not explained.

    ``drained_phi_zero_branch``: a capacity pair along phi that starts at
    phi = 0 in drained mode. There the module uses the undrained forms of sc, dc
    and ic with c', and above 0 the drained forms, whose limits as phi -> 0
    differ (for example ic tends to 1 - 0.486 H/(A' c') rather than
    0.5 + 0.5 sqrt(1 - H/(A' c'))).

    ``hansen_k_step``: a capacity pair along D with D/B' <= 1 at the lower depth
    and D/B' > 1 at the upper one, where k = arctan(D/B') at the upper depth is
    below k = D/B' at the lower one. Brinch Hansen's k is D/B' up to D/B' = 1
    and arctan(D/B') above, so k falls from 1 to pi/4 just above D = B' and
    stays below 1 until D/B' = tan(1) = 1.557 (#6027, #6073). B' is the
    smaller effective dimension, as in the module. The test on k keeps the
    cause from covering a drop where the depth factor did not fall.
    """
    if violation.invariant == "capacity non-decreasing in D":
        lo, hi = violation.cells
        row_lo = table[table.index[table.key(lo)]]
        row_hi = table[table.index[table.key(hi)]]
        r_lo = float(lo["D"]) / min(row_lo["b_eff_m"], row_lo["l_eff_m"])
        r_hi = float(hi["D"]) / min(row_hi["b_eff_m"], row_hi["l_eff_m"])
        if r_lo <= 1.0 < r_hi and _hansen_k(r_hi) < _hansen_k(r_lo):
            return "hansen_k_step"
        return None
    if violation.invariant != "capacity non-decreasing in phi":
        return None
    lo = violation.cells[0]
    row_lo = table[table.index[table.key(lo)]]
    if row_lo["condition"] == "drained" and float(lo["phi"]) == 0.0:
        return "drained_phi_zero_branch"
    return None


def lookup_capacity(table: Table, outputs: Optional[Sequence[str]] = None,
                    **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that refuses a bad point.

    Refused: a missing swept input, a value that is not a real number (see
    :func:`_real`: Booleans, also wrapped in a 0-d array, arrays, complex numbers,
    time deltas, strings, ``Decimal`` and masked arrays), a non-finite value, a key that is neither a
    swept input nor a fixed input of the table, and a fixed input given with a
    value other than the table's (for example ``h=0.2`` in ``clay_footprint``,
    which holds h at 0). A fixed input equal to the table's value is accepted.
    """
    def _num(a, x):
        v = _real(x, a)
        if not math.isfinite(v):
            raise ValueError(f"{a} must be finite, got {x!r}")
        return v

    fixed = dict(table.fixed)
    unknown = sorted(set(point) - set(table.inputs) - set(fixed))
    if unknown:
        raise ValueError(f"{unknown} are neither swept inputs {table.inputs} nor fixed "
                         f"inputs {sorted(fixed)} of this table")
    for k in set(point) & set(fixed):
        want, got = fixed[k], point[k]
        if isinstance(want, str):
            if got != want:
                raise ValueError(f"{k} is fixed at {want!r} in this table, got {got!r}")
        elif _num(k, got) != float(want):
            raise ValueError(f"{k} is fixed at {want!r} in this table, got {got!r}")
    clean = {}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = _num(a, point[a])
    result = lookup(table, clean, outputs)
    if not result.outside_grid and any(clean[a] not in table.axes[a] for a in clean):
        result.apply_cell(cell(**table.fixed, **clean))
    return result

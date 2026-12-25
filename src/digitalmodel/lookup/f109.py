"""Lookup table: DNV-RP-F109 absolute lateral static stability (clause 3.6).

Each cell calls the module code; no formula of the stability check is repeated:

1. :func:`digitalmodel.subsea.pipeline.free_span.wave_velocity.compute_wave_velocity`
   gives the significant velocity ``Us`` and mean zero up-crossing period
   ``Tu`` at the pipe centre (JONSWAP, linear wave theory) from ``Hs`` and ``Tp``;
2. the extreme-cycle amplitude is ``U* = k_U Us`` with
   ``k_U = 0.5 (sqrt(2 ln tau) + 0.5772 / sqrt(2 ln tau))``, ``tau = T_storm / Tu``,
   approximately (Gumbel) the expected largest of ``tau`` Rayleigh amplitudes
   when ``Us = 2 sigma``.
   The period is ``T* = k_T Tu``. These two lines are the only arithmetic done
   here, because the module takes ``U*`` and ``T*`` as inputs;
3. :func:`~digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.diameter_mean_current`
   gives the diameter-mean transverse current ``V*`` for each seabed roughness;
4. :func:`~digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.low_kc_horizontal_coefficient`
   adjusts the horizontal coefficient where ``KC* < KC_anchor``;
5. :func:`~digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.absolute_peak_loads`
   gives the peak horizontal and vertical loads;
6. :func:`~digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.absolute_stability_margin`
   gives the required weight, the utilisations and the stability ratio
   ``W_s / W_required``.

The module needs the peak load coefficients ``C_H`` and ``C_Z`` and the factor
``gamma_SC`` as explicit inputs, and distributes no table values. This table
holds ``C_H = 2.5``, ``C_Z = 1.5`` and ``KC_anchor = 4``, the values used in
the module's own tests, not values of DNV-RP-F109 Tables 3-9 and 3-10, and
``gamma_SC = 1`` (unfactored: divide a ratio by gamma_SC for a factored one).
Generalised lateral stability (clause 3.5) is OPEN in the module, so it has
no table.

Soil types are columns of the same cell (one seabed roughness each), so the
ordering invariant compares them at the same inputs; friction is an axis.
"""

from __future__ import annotations

import math
import numbers
from functools import lru_cache
from typing import Any, Mapping, Optional, Sequence

import numpy as np

from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    absolute_peak_loads,
    absolute_stability_margin,
    diameter_mean_current,
    low_kc_horizontal_coefficient,
)
from digitalmodel.subsea.pipeline.free_span.wave_velocity import compute_wave_velocity

__all__ = [
    "SOILS",
    "FIXED",
    "FLAGS",
    "k_u_factor",
    "f109_cell",
    "base_grid",
    "build_table",
    "f109_invariants",
    "lookup_stability",
]

# Seabed roughness z0 (m) per soil type, ordered smooth to rough. Values are
# marked 'assumed' in docs/lookup/f109/README.md (not confirmed from two sources).
SOILS: dict[str, float] = {
    "clay": 5e-6,  # silt and clay
    "fine_sand": 1e-5,
    "medium_sand": 4e-5,
    "coarse_sand": 1e-4,
}

FIXED: dict[str, float] = {
    "depth_m": 40.0,  # water depth
    "z_ref_m": 3.0,  # current reference height above the seabed
    "heading_rad": math.pi / 2,  # current perpendicular to the pipe
    "rho_w": 1025.0,  # sea water, kg/m3
    "C_H": 2.5,  # module test value, not a Table 3-9 value
    "C_Z": 1.5,  # module test value, not a Table 3-10 value
    "KC_anchor": 4.0,  # module test value
    "gamma_SC": 1.0,  # unfactored
    "storm_s": 10800.0,  # 3 h sea state
    "k_T": 1.0,  # T* = Tu
}

# Uplift never governs here: with no passive resistance the lateral requirement
# F_H / mu + F_Z is never below the uplift requirement F_Z, so it is no flag.
FLAGS: tuple[str, ...] = ("low_kc",)
EULER_GAMMA = 0.5772
_AXES = ("W_s", "D", "Hs", "Tp", "V_ref", "mu")


def k_u_factor(tau: float) -> float:
    """Expected largest of ``tau`` Rayleigh amplitudes over ``Us`` (Gumbel approximation)."""
    if not (math.isfinite(tau) and tau > 1.0):
        raise ValueError(f"tau must be finite and > 1, got {tau!r}")
    r = math.sqrt(2.0 * math.log(tau))
    return 0.5 * (r + EULER_GAMMA / r)


def _real(name: str, v: Any) -> float:
    """``v`` as a finite float. A bool, text, time span, complex or array is refused.

    The check runs before the cast: ``float(True)`` is 1.0 and would get past
    the module's own refusal of booleans (#6334).
    """
    if isinstance(v, np.ndarray) and v.ndim == 0:
        v = v[()]
    if (isinstance(v, (bool, np.bool_, np.timedelta64, np.datetime64))
            or not isinstance(v, numbers.Real)):
        raise TypeError(f"{name} must be a real number, got {v!r}")
    x = float(v)
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {v!r}")
    return x


@lru_cache(maxsize=None)
def _wave(Hs: float, Tp: float, D: float, depth: float) -> tuple[float, float]:
    res = compute_wave_velocity(Hs, Tp, depth, 0.0, pipe_od_m=D)
    return res.Uw_ms, res.Tu_s


def f109_cell(
    W_s: float,
    D: float,
    Hs: float,
    Tp: float,
    V_ref: float,
    mu: float,
    *,
    depth_m: float = FIXED["depth_m"],
    z_ref_m: float = FIXED["z_ref_m"],
    heading_rad: float = FIXED["heading_rad"],
    rho_w: float = FIXED["rho_w"],
    C_H: float = FIXED["C_H"],
    C_Z: float = FIXED["C_Z"],
    KC_anchor: float = FIXED["KC_anchor"],
    gamma_SC: float = FIXED["gamma_SC"],
    storm_s: float = FIXED["storm_s"],
    k_T: float = FIXED["k_T"],
    soils: Optional[Mapping[str, float]] = None,
) -> dict:
    """One cell: submerged weight ``W_s`` (N/m), coated diameter ``D`` (m),
    ``Hs`` (m), ``Tp`` (s), reference current ``V_ref`` (m/s) and friction ``mu``.

    The six inputs must be real numbers: Python or NumPy ints and floats (a
    0-d array of one is accepted). A bool (``True`` would read as 1.0), text,
    ``timedelta64``, complex or ``None`` raises ``TypeError``; a NaN or
    infinite value raises ``ValueError``.
    """
    W_s, D, Hs, Tp, V_ref, mu = (
        _real(n, x) for n, x in zip(_AXES, (W_s, D, Hs, Tp, V_ref, mu)))
    if D <= 0.0:
        raise ValueError(f"D must be positive, got {D!r}")
    soils = dict(SOILS if soils is None else soils)
    Us, Tu = _wave(Hs, Tp, D, float(depth_m))
    if not (Us > 0.0 and Tu > 0.0):
        raise ValueError("no wave velocity at the pipe: the zero-wave limit is OPEN in the module")
    kU = k_u_factor(storm_s / Tu)
    U_star, T_star = kU * Us, k_T * Tu
    KC = U_star * T_star / D
    low_kc = KC < KC_anchor
    C_H_used = low_kc_horizontal_coefficient(KC, KC_anchor, C_H) if low_kc else C_H
    out = {
        "Us": Us,
        "Tu": Tu,
        "k_U": kU,
        "U_star": U_star,
        "T_star": T_star,
        "KC": KC,
        "C_H_used": C_H_used,
        "steepness": Hs / (9.80665 * Tp**2 / (2 * math.pi)),  # Hs over deep-water peak length
        "low_kc": low_kc,
    }
    for s, z0 in soils.items():
        V_star = diameter_mean_current(V_ref, D, z_ref_m, z0, heading_rad)
        loads = absolute_peak_loads(rho_w, D, U_star, T_star, V_star, C_H_used, C_Z, 1.0, 1.0)
        m = absolute_stability_margin(W_s, loads.horizontal_N_m, loads.lift_N_m, mu, gamma_SC)
        ratio = m.weight_margin_ratio
        out.update({
            f"V_star_{s}": V_star,
            f"M_{s}": loads.current_ratio,
            f"F_H_{s}": loads.horizontal_N_m,
            f"F_Z_{s}": loads.lift_N_m,
            f"required_{s}": m.required_weight_N_m,
            f"log10_required_{s}": math.log10(m.required_weight_N_m),
            f"ratio_{s}": math.nan if ratio is None else ratio,
            f"util_{s}": max(m.lateral_utilisation, m.vertical_utilisation),
            f"stable_{s}": m.is_stable,
            f"governing_{s}": m.governing_check,
            f"KC_module_{s}": loads.KC_extreme,
        })
    return out


def base_grid() -> dict:
    """Base axis values (refinement adds midpoints between them)."""
    # The ratio is exactly W_s / W_required and W_required does not depend on
    # W_s, so four weights suffice; lookup_stability is exact along W_s.
    return {
        "W_s": [50.0, 500.0, 5000.0, 20000.0],
        "D": [0.1, 0.25, 0.5, 1.0, 1.5],
        "Hs": [0.5, 1.0, 2.0, 4.0, 7.0, 10.0],
        "Tp": [4.0, 6.0, 8.0, 11.0, 15.0, 20.0],
        "V_ref": [0.0, 0.25, 0.5, 1.0, 1.5],
        "mu": [0.1, 0.2, 0.4, 0.6, 1.0],
    }


def build_table(
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: int = 150_000,
    max_passes: int = 4,
    log_tol: float = 0.15,
) -> Table:
    """Sweep :func:`f109_cell` (defaults: :func:`base_grid`).

    Midpoints are added where the log10 required weight of clay or coarse
    sand changes by more than ``log_tol`` between neighbours, or where the
    low-KC adjustment turns on or off.
    """
    table = sweep(
        f109_cell,
        dict(grid or base_grid()),
        flags=FLAGS,
        refine_tol={"log10_required_clay": log_tol, "log10_required_coarse_sand": log_tol},
        refine=refine,
        axis_scale={"W_s": "log", "D": "log", "Hs": "log", "Tp": "log", "mu": "log"},
        max_cells=max_cells,
        max_passes=max_passes,
    )
    table.meta.update({
        "functions": [
            "digitalmodel.subsea.pipeline.free_span.wave_velocity.compute_wave_velocity",
            "digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.diameter_mean_current",
            "digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.low_kc_horizontal_coefficient",
            "digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.absolute_peak_loads",
            "digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.absolute_stability_margin",
        ],
        "fixed_inputs": dict(FIXED),
        "soils_z0_m": dict(SOILS),
    })
    return table


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
def _ordered(row) -> bool:
    vals = [row[f"ratio_{s}"] for s in SOILS]
    return all(b >= a * (1 - 1e-9) for a, b in zip(vals, vals[1:]))


def _describe_ordered(row) -> str:
    return "ratio by soil, smooth to rough: " + ", ".join(
        f"{s} {row[f'ratio_{s}']:.9g}" for s in SOILS)


def _consistent(row) -> bool:
    for s in SOILS:
        r, u = row[f"ratio_{s}"], row[f"util_{s}"]
        if not math.isclose(r * u, 1.0, rel_tol=1e-9):
            return False
        if bool(row[f"stable_{s}"]) != (u <= 1.0 or math.isclose(u, 1.0, rel_tol=1e-9)):
            return False
    return True


def _describe_consistent(row) -> str:
    return "; ".join(f"{s}: ratio {row[f'ratio_{s}']:.9g}, util {row[f'util_{s}']:.9g}, "
                     f"stable {row[f'stable_{s}']}" for s in SOILS)


def f109_invariants(with_axes: bool = True) -> list:
    """Declared invariants. ``with_axes=False`` keeps the per-cell ones only."""
    numeric = ["Us", "Tu", "U_star", "KC", "C_H_used"] + [
        f"{c}_{s}" for s in SOILS for c in ("V_star", "F_H", "F_Z", "required", "ratio", "util")]
    out = [
        NoNaN(numeric),
        RowRule("rougher seabed never lowers the ratio", _ordered, _describe_ordered),
        RowRule("ratio x utilisation = 1 and stable iff utilisation <= 1",
                _consistent, _describe_consistent),
    ]
    if with_axes:
        for s in SOILS:
            out += [
                Monotone(f"ratio_{s}", "W_s", "non_decreasing",
                         name=f"{s}: more weight never lowers the ratio"),
                Monotone(f"ratio_{s}", "Hs", "non_increasing",
                         name=f"{s}: larger waves never raise the ratio"),
                Monotone(f"ratio_{s}", "V_ref", "non_increasing",
                         name=f"{s}: more current never raises the ratio"),
                Monotone(f"ratio_{s}", "mu", "non_decreasing",
                         name=f"{s}: more friction never lowers the ratio"),
            ]
    return out


def break_cause(table: Table, violation) -> str:
    """Known cause of an invariant break, or ``"unexplained"``.

    ``"low_kc_current"``: a larger-wave pair whose smaller-wave cell is in
    the low-KC branch with current above the wave amplitude (M > 1). There
    ``C_H = C_H_anchor KC_anchor / KC`` makes the horizontal peak
    ``C_H_anchor KC_anchor D / (U* T*) x 0.5 rho D (U* + V*)^2``, and
    ``(U + V)^2 / U`` falls as ``U`` rises while ``U < V``. Without current
    the same load rises with ``U``.
    """
    name = violation.invariant
    if "larger waves" not in name:
        return "unexplained"
    soil = name.split(":")[0]
    lo = table[table.index[table.key(violation.cells[0])]]
    if lo["low_kc"] and lo[f"M_{soil}"] > 1.0:
        return "low_kc_current"
    return "unexplained"


# Outputs that are not numbers: they are never interpolated, only taken from a
# direct call of f109_cell at the point.
_CATEGORICAL_KINDS = ("stable", "governing")


def _is_categorical(c: str) -> bool:
    kind, _, soil = c.partition("_")
    return c == "low_kc" or (kind in _CATEGORICAL_KINDS and soil in SOILS)


def _verdict_columns(table: Table) -> list:
    """``stable_<soil>`` and ``governing_<soil>`` of the table, wherever it keeps them."""
    return [c for c in list(table.outputs) + list(table.flags)
            if c != "low_kc" and _is_categorical(c)]


def lookup_stability(table: Table, outputs: Optional[Sequence[str]] = None,
                     *, verify: bool = True, **point: float) -> LookupResult:
    """Interpolate at ``point``, and confirm every pass by a direct call.

    ``point`` must name exactly the table's swept inputs (``W_s``, ``D``,
    ``Hs``, ``Tp``, ``V_ref``, ``mu``). Any other keyword, such as
    ``gamma_SC`` or ``depth_m``, raises ``ValueError``: the table holds those
    fixed (see :data:`FIXED`), so call :func:`f109_cell` to change them. A
    NaN or infinite input and ``W_s <= 0`` raise ``ValueError``; a bool,
    text, ``timedelta64`` or complex input raises ``TypeError``; an unknown
    output raises ``KeyError``.

    The default outputs are the table's numeric outputs plus the verdicts
    ``stable_<soil>`` and ``governing_<soil>``. ``result.flags`` holds only
    ``low_kc``, and ``result.trusted`` is False only outside the grid, across
    the low-KC switch or with a NaN corner: a verdict that changes over the
    cell does not lower it, because verdicts are never interpolated.

    ``required_<soil>`` is interpolated as ``log10_required_<soil>`` (the
    required weight spans several decades between nodes), and ``ratio_<soil>``
    and ``util_<soil>`` are then formed with the point's own ``W_s``, so they
    are exact along ``W_s``. Other numeric outputs are interpolated linearly.

    With ``verify=True`` (default) :func:`f109_cell` is called at the point,
    and every requested value is replaced by the direct one, when either an
    interpolated demand passes (``required_<soil>`` or its log10 at most
    ``W_s``, ratio ``>= 1``, utilisation ``<= 1``; each alone suffices) or a
    non-numeric output (``stable_<soil>``, ``governing_<soil>``, ``low_kc``)
    is requested. Interpolation can put a failing pipe above 1 (in the
    low-KC branch by more than a factor of ten, #6253), so no pass is
    returned unconfirmed. ``result.verified`` is then True. An interpolated
    fail is returned as is; it can be a false fail, never a false pass.
    With ``verify=False`` the values are the raw interpolation and a
    non-numeric output raises ``ValueError``.
    """
    inputs = list(table.inputs)
    extra = sorted(set(point) - set(inputs))
    if extra:
        raise ValueError(
            f"unsupported inputs {extra}: the table fixes them (FIXED); "
            "call f109_cell to change them")
    missing = [a for a in inputs if a not in point]
    if missing:
        raise KeyError(f"point lacks swept inputs {missing}")
    point = {k: _real(k, v) for k, v in point.items()}
    W = point["W_s"]
    if not W > 0.0:
        raise ValueError(f"W_s must be positive, got {W!r}")
    if isinstance(outputs, str):
        raise TypeError("outputs must be a list of column names, not one string")
    verdicts = _verdict_columns(table)
    known = set(table.outputs)
    wanted = list(dict.fromkeys(outputs or list(table.outputs) + verdicts))
    derived = {}
    plain = []
    categorical = []
    demand = []  # soils whose required weight is asked for in any form
    for c in wanted:
        kind, _, soil = c.partition("_")
        if kind in ("ratio", "util", "required") and soil in SOILS:
            derived[c] = (kind, soil)
            plain.append(f"log10_required_{soil}")
            demand.append(soil)
        elif c.startswith("log10_required_") and c[len("log10_required_"):] in SOILS:
            plain.append(c)
            demand.append(c[len("log10_required_"):])
        elif _is_categorical(c):
            categorical.append(c)
        elif c in known:
            plain.append(c)
        else:
            raise KeyError(f"unknown output {c!r}")
    if categorical and not verify:
        raise ValueError(f"{categorical} are not numbers and need a direct call: use verify=True")
    res = lookup(table, point, list(dict.fromkeys(plain)))
    # The verdicts are bool and text, so the lookup core holds them as flags
    # (#6527). They are served only by a direct call, so they neither mark a
    # boundary nor appear in ``flags``: ``trusted`` concerns the interpolation,
    # and the low-KC switch is the only regime change it crosses.
    res.flag_boundary = [f for f in res.flag_boundary if f not in verdicts]
    res.flags = {f: v for f, v in res.flags.items() if f not in verdicts}
    values = {c: v for c, v in res.values.items() if c in wanted}
    for c, (kind, soil) in derived.items():
        req = 10.0 ** res.values[f"log10_required_{soil}"]
        if kind == "required":
            values[c] = req
        elif kind == "ratio":
            values[c] = W / req
        else:
            values[c] = req / W
    # A demand at or below the supplied weight is a pass in every form it is
    # asked for (ratio, utilisation, required weight or its log10), so each one
    # is confirmed. Only a finite demand above W_s skips the direct call: a NaN
    # (missing column or node) is not a fail, so it is confirmed too.
    passed = any(not 10.0 ** res.values[f"log10_required_{s}"] > W
                 for s in dict.fromkeys(demand))
    res.verified = False
    if verify and (categorical or passed):
        cell = f109_cell(**{a: point[a] for a in inputs})
        values = {c: cell[c] for c in wanted}
        res.verified = True
    res.values = {c: values[c] for c in wanted}
    return res

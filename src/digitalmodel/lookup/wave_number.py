"""Lookup tables: linear wave dispersion, wave number and wavelength (P14 module 22).

Each cell calls the module code and repeats no dispersion solve:

* :func:`digitalmodel.hydrodynamics.diffraction.long_wave_limits.wavenumber`, the
  function the Deckhand tool ``wave_number`` ports, for the ``dispersion`` and
  ``universal`` tables;
* :func:`digitalmodel.wave_loads.theory.apparent_period` for the ``current``
  table (Doppler shift on a uniform in-line current, the only dispersion solve
  in the repository that takes a current);
* the repository's other public dispersion solvers for the ``solvers`` table
  (see :data:`SOLVERS`).

Four tables (see ``docs/lookup/wave_number/README.md``):

``dispersion``
    Axes wave period ``T`` (s) and water depth ``h`` (m) over the input limits
    of the Deckhand tool (0.1 to 90,000 s, 0.01 to 12,000 m), standard gravity.
``universal``
    One axis, ``log10_s`` with ``s = omega^2 h / g`` (the deep-water ``k0 h``).
    Linear dispersion depends on ``s`` alone, so this 1-D table holds every
    period, depth and gravity; :func:`lookup_wave` reads it.
``current``
    Axes ``U`` (m/s, uniform in-line current, + following), ``T`` and ``h``.
    A cell the module refuses as blocked is NaN with the flag ``blocked``.
``solvers``
    The base ``dispersion`` grid, solved by every other public dispersion
    solver, each checked against its own gravity.

Invariants (every cell):

``dispersion``: no NaN; k falls as T rises (fixed h) and as h rises (fixed T);
L rises with T and h; ``|omega^2 - g k tanh(k h)| <= 1e-9 omega^2``;
``0 < L/L0 <= 1`` and ``0 < L/Ls <= 1`` (finite depth is shorter than both
limits, ``L0 = g T^2 / (2 pi)``, ``Ls = T sqrt(g h)``); L/L0 rises with h and
falls with T, L/Ls the reverse; and the two limit bounds, which need only the
inputs: ``L/L0 >= tanh(s)`` (so L tends to L0 as s grows, deep water) and,
where ``s < 3``, ``L/Ls >= sqrt(1 - s/3)`` (so L tends to Ls as s falls,
shallow water). Both follow from ``x tanh x = s`` with ``x = k h``: ``x >= s``,
and ``x coth x <= 1 + x^2/3``.

``universal``: the same residual and limit bounds, ``kh`` rising with ``s``,
L/L0 rising and L/Ls falling with ``s``.

``current``: ``|sigma^2 - g k tanh(k h)| <= 1e-9 sigma^2`` with
``sigma = 2 pi / T_app`` and ``sigma = omega - k U``; k falls as U rises
(a following current lengthens the wave); ``T_app > T`` exactly when
``U > 0``; at ``U = 0`` k equals the still-water k; blocking does not undo as U
falls or T falls; and a deep-water bound on blocking: a wave with
``U < -g / (4 omega)`` is always blocked, and where the blocking wave number
``g / (4 U^2)`` is deep (``k h >= 10``) a wave with ``U > -g / (4 omega)``
is never blocked (deep-water ``omega_max = g / (4 |U|)``).

``solvers``: every solver's k is finite and meets its own relation
``|omega^2 - g k tanh(k h)| <= 1e-9 omega^2``.
"""

from __future__ import annotations

import math
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.common import validate
from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber
from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.wave_loads.theory import apparent_period
from digitalmodel.wave_loads.theory import wave_number as _wave_loads_k

__all__ = [
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "G",
    "RESIDUAL_TOL",
    "SOLVERS",
    "SOLVER_BREAK_ISSUES",
    "dispersion_cell",
    "universal_cell",
    "current_cell",
    "solvers_cell",
    "build_table",
    "build_all",
    "invariants",
    "lookup_wave",
    "lookup_current",
]

G = 9.80665  # standard gravity, the module default (m/s2)
RESIDUAL_TOL = 1e-9
TWO_PI = 2.0 * math.pi
TABLES = ("dispersion", "universal", "current", "solvers")
MAX_CELLS = {"dispersion": 250_000, "universal": 20_000, "current": 120_000,
             "solvers": 10_000}


def _sig(x: float) -> float:
    return float(f"{x:.6g}")


def _log_axis(lo: float, hi: float, per_decade: int, extra: Sequence[float]) -> list:
    a, b = math.log10(lo), math.log10(hi)
    n0, n1 = math.ceil(a * per_decade - 1e-9), math.floor(b * per_decade + 1e-9)
    vals = {_sig(10.0 ** (i / per_decade)) for i in range(n0, n1 + 1)}
    vals |= {float(v) for v in extra} | {float(lo), float(hi)}
    return sorted(v for v in vals if lo <= v <= hi)


# Ranges. The module takes any omega > 0 and depth > 0. The axes use the input
# limits of the Deckhand tool (period 0.1 to 90,000 s, depth 0.01 to 12,000 m).
# The current table uses wind-sea and swell periods (the tool's 1-30 s unit
# check, from 0.5 s) and currents to 3 m/s either way; the module states none.
_T_ROUND = [0.5, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 12, 14, 15, 16, 18, 20, 25, 30, 60, 120,
            300, 600, 1800, 3600, 43200, 86400]
_H_ROUND = [0.5, 1, 2, 3, 5, 10, 15, 20, 25, 30, 40, 50, 75, 100, 150, 200, 300, 500, 1000,
            1500, 2000, 3000, 4000, 6000]
AXES = {
    "T": _log_axis(0.1, 90000.0, 10, _T_ROUND),
    "h": _log_axis(0.01, 12000.0, 10, _H_ROUND),
    "log10_s": [round(-12.0 + 0.05 * i, 2) for i in range(int(19 / 0.05) + 1)],
    "U": [-3.0, -2.5, -2.0, -1.5, -1.0, -0.75, -0.5, -0.4, -0.3, -0.2, -0.1, -0.05, 0.0,
          0.05, 0.1, 0.2, 0.3, 0.5, 0.75, 1.0, 1.5, 2.0, 2.5, 3.0],
    "T_current": _log_axis(0.5, 30.0, 10, [1, 2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25]),
    "h_current": [1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0, 200.0, 500.0, 1000.0, 3000.0],
}
_TABLE_AXES = {"dispersion": ("T", "h"), "universal": ("log10_s",),
               "current": ("U", "T", "h"), "solvers": ("T", "h")}
_FUNCTIONS = {
    "dispersion": "digitalmodel.hydrodynamics.diffraction.long_wave_limits.wavenumber",
    "universal": "digitalmodel.hydrodynamics.diffraction.long_wave_limits.wavenumber",
    "current": "digitalmodel.wave_loads.theory.apparent_period",
    "solvers": "the functions in SOLVERS",
}


def _residual(omega: float, k: float, h: float, g: float) -> float:
    """``|omega^2 - g k tanh(k h)| / omega^2``."""
    return abs(omega * omega - g * k * math.tanh(k * h)) / (omega * omega)


def dispersion_cell(T: float, h: float, g: float = G) -> dict:
    """One cell of ``dispersion``: period (s), depth (m), gravity (m/s2).

    NaN, infinite, zero, negative and boolean inputs are refused (``ValueError``).
    """
    T, h, g = _finite("T", T), _finite("h", h), _finite("g", g)
    omega = TWO_PI / T
    k = wavenumber(omega, h, g)
    L = TWO_PI / k
    # Form dimensionless ratios directly when the dimensional limits overflow.
    s = _finite("omega^2 h / g", omega * omega * h / g)
    kh = _finite("kh", k * h)
    L0 = g * T * T / TWO_PI
    Ls = T * math.sqrt(g * h)
    h_over_L = _finite("h/L", h / L)
    return {
        "k": k,
        "L": L,
        "c": L / T,
        "kh": kh,
        "s": s,
        "h_over_L": h_over_L,
        "L_over_L0": L / L0 if 0 < L0 < math.inf else s / kh,
        "L_over_Ls": L / Ls if 0 < Ls < math.inf else math.sqrt(s) / kh,
        "log10_k": math.log10(k),
        "residual": _residual(omega, k, h, g),
        # The Deckhand tool's regime labels (h/L > 1/2 deep, h/L < 1/20 shallow).
        "deep": h_over_L > 0.5,
        "shallow": h_over_L < 0.05,
    }


def universal_cell(log10_s: float) -> dict:
    """One cell of ``universal``: ``log10(omega^2 h / g)``.

    Solved at h = 1 m and g = G with ``omega = sqrt(s g)``; the module solves
    ``x tanh x = s`` for ``x = k h`` whatever h and g are.
    """
    try:
        s = 10.0 ** _finite("log10_s", log10_s, positive=False)
    except OverflowError as exc:
        raise ValueError("log10_s is outside the floating-point range") from exc
    omega = math.sqrt(s * G)
    kh = wavenumber(omega, 1.0, G)
    return {
        "s": s,
        "kh": kh,
        "log10_kh": math.log10(kh),
        "L_over_L0": s / kh,
        "L_over_Ls": math.sqrt(s) / kh,
        "residual": _residual(omega, kh, 1.0, G),
    }


def _blocking_possible(U: float, omega: float, h: float) -> bool:
    """Check a reported block without solving for k. U is opposing."""
    if -U >= G / (4 * omega):
        return True
    # Maximise sqrt(g k tanh(k h)) + U k. With q = |U| sqrt(k/g)
    # the frequency is non-positive for q >= 1. Scale by |U|/g.
    from scipy.optimize import minimize_scalar

    def deficit(q):
        kh = (G / -U) * h / -U * q * q
        return q * q - q * math.sqrt(math.tanh(kh))

    peak = minimize_scalar(deficit, bounds=(0, 1), method="bounded", options={"xatol": 1e-12})
    return peak.success and -peak.fun <= omega * (-U / G)


def current_cell(U: float, T: float, h: float) -> dict:
    """One cell of ``current``: current (m/s, + following), period (s), depth (m).

    ``T`` is the period at a fixed point (absolute period), as in the module.
    A non-finite or boolean current, and a bad period or depth, are refused.
    A failed solve that contradicts the peak frequency raises ValueError.
    """
    U = _finite("U", U, positive=False)
    T, h = _finite("T", T), _finite("h", h)
    omega = TWO_PI / T
    _finite("omega^2", omega * omega)
    k_still = _finite("k_still", _wave_loads_k(T, h))
    nan = math.nan
    try:
        T_app, k, vi = apparent_period(T, h, U)
    except ArithmeticError as exc:
        raise ValueError("U, T or h outside the current solver's numeric range") from exc
    except ValueError as exc:
        if "block" not in str(exc):
            raise
        # The solver scans discrete wave numbers and can miss a narrow pair
        # of roots. A following current cannot block a wave either.
        if U >= 0 or not _blocking_possible(U, omega, h):
            raise ValueError("current solver could not resolve the blocking boundary") from exc
        return {"k": nan, "L": nan, "T_app": nan, "sigma": nan, "k_still": k_still,
                "L_over_L_still": nan, "residual": nan, "sigma_error": nan,
                "blocked": True}
    sigma = _finite("sigma", TWO_PI / T_app)
    _finite("sigma^2", sigma * sigma)
    residual = _residual(sigma, k, h, G)
    if not residual <= RESIDUAL_TOL:
        raise ValueError("U, T or h outside the current solver's resolved range")
    return {
        "k": k,
        "L": TWO_PI / k,
        "T_app": T_app,
        "sigma": sigma,
        "k_still": k_still,
        "L_over_L_still": k_still / k,
        "residual": residual,
        "sigma_error": abs(sigma - (omega - k * vi)) / omega,
        "blocked": False,
    }


def _import_solvers() -> dict:
    from digitalmodel.hydrodynamics.capytaine.screening import finite_depth_wave_number
    from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
        wave_number as fs_k,
    )
    from digitalmodel.motion_forecast.reconstruct import wavenumber as mf_k
    from digitalmodel.solvers.openfoam.validation.wave_tank import (
        GRAVITY as TANK_G,
        dispersion_wavenumber,
    )
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion
    from digitalmodel.wind_energy.waves import wave_number as we_k

    fs_g = 9.81  # forward_speed.wave_number default g

    return {
        # name: (gravity the solver uses, k(T, h))
        "long_wave_limits": (G, lambda T, h: wavenumber(TWO_PI / T, h)),
        "wave_loads": (G, _wave_loads_k),
        "solve_dispersion": (G, lambda T, h: float(solve_dispersion(np.array([TWO_PI / T]), h)[0])),
        "wind_energy": (G, we_k),
        "capytaine_screening": (G, lambda T, h: finite_depth_wave_number(T, h, G)),
        "wave_tank": (TANK_G, dispersion_wavenumber),
        "motion_forecast": (G, lambda T, h: mf_k(TWO_PI / T, h)),
        "forward_speed": (fs_g, lambda T, h: float(fs_k(np.array([TWO_PI / T]), h)[0])),
    }


SOLVERS = (
    "long_wave_limits",  # hydrodynamics.diffraction.long_wave_limits.wavenumber
    "wave_loads",  # wave_loads.theory.wave_number (solve_dispersion, tol 1e-13)
    "solve_dispersion",  # subsea.pipeline.free_span.wave_velocity.solve_dispersion, default tol
    "wind_energy",  # wind_energy.waves.wave_number (solve_dispersion, default tol)
    "capytaine_screening",  # hydrodynamics.capytaine.screening.finite_depth_wave_number
    "wave_tank",  # solvers.openfoam.validation.wave_tank.dispersion_wavenumber (g 9.81)
    "motion_forecast",  # motion_forecast.reconstruct.wavenumber
    "forward_speed",  # hydrodynamics.parametric_hull_analysis.forward_speed.wave_number (g 9.81)
)
_SOLVER_FUNCS: dict = {}
# Historical residual breaks in the original sweep (fixed on main):
# an absolute stopping tolerance, which is loose where k (or k h) is small.
SOLVER_BREAK_ISSUES = {
    "solve_dispersion": 6389,  # tol 1e-8 on the Newton step in k h
    "wind_energy": 6389,  # calls solve_dispersion with the default tol
    "capytaine_screening": 6390,  # brentq xtol 1e-14 in k
    "forward_speed": 6391,  # tol 1e-10 on the Newton step in k
}


def solvers_cell(T: float, h: float) -> dict:
    """One cell of ``solvers``: k and the residual of each solver in :data:`SOLVERS`.

    A solver that raises gives NaN and its name in ``errors``.
    """
    T, h = _finite("T", T), _finite("h", h)
    if not _SOLVER_FUNCS:
        _SOLVER_FUNCS.update(_import_solvers())
    omega = TWO_PI / T
    _finite("omega^2", omega * omega)
    row, errors = {}, []
    for name in SOLVERS:
        g, func = _SOLVER_FUNCS[name]
        try:
            k = float(func(T, h))
            res = _residual(omega, k, h, g)
        except (ValueError, ArithmeticError, RuntimeError) as exc:
            k, res = math.nan, math.nan
            errors.append(f"{name}: {type(exc).__name__}")
        row[f"k_{name}"] = k
        row[f"res_{name}"] = res
    row["errors"] = "; ".join(errors)
    return row


def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    over = _overrides("grid", overrides, _TABLE_AXES[name])

    def default(a):
        if name == "current" and a in ("T", "h"):
            return AXES[f"{a}_current"]
        return AXES[a]

    grid = {}
    for a in _TABLE_AXES[name]:
        values = over.get(a, default(a))
        if (isinstance(values, (str, bytes, bytearray)) or not hasattr(values, "__iter__")
                or isinstance(values, np.ndarray) and values.ndim == 0):
            raise ValueError(f"{a} needs a sequence of coordinates")
        grid[a] = [_finite(a, v, positive=a in ("T", "h")) for v in values]
    return grid


def _overrides(label, values, keys):
    if values is None:
        return {}
    if not isinstance(values, Mapping) or set(values) - set(keys):
        raise ValueError(f"{label} must map names from {keys} to overrides")
    return values


_UNITS = {
    "dispersion": {"T": "s", "h": "m", "k": "rad/m", "L": "m", "c": "m/s", "kh": "-",
                   "s": "-", "h_over_L": "-", "L_over_L0": "-", "L_over_Ls": "-"},
    "universal": {"log10_s": "-", "s": "-", "kh": "-", "L_over_L0": "-", "L_over_Ls": "-"},
    "current": {"U": "m/s", "T": "s", "h": "m", "k": "rad/m", "L": "m", "T_app": "s",
                "sigma": "rad/s", "k_still": "rad/m"},
    "solvers": {"T": "s", "h": "m"},
}


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
    ratio_tol: float = 0.002,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    ``dispersion``: geometric midpoints where neighbouring L/L0 or L/Ls differ by
    more than ``ratio_tol``. The regime flags are attached after the sweep (a
    flag boundary is a curve ``h ~ T^2``, which midpoint refinement could only
    follow by filling the plane). ``universal``: midpoints where L/L0 or L/Ls
    differ by more than ``ratio_tol / 20``. ``current``: midpoints where the
    blocked flag flips or L / L_still changes by more than ``5 ratio_tol``.
    ``solvers``: the base grid only.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    if (isinstance(max_cells, (bool, np.timedelta64))
            or not isinstance(max_cells, (int, np.integer)) or max_cells < 1):
        raise ValueError("max_cells must be a positive integer")
    if not isinstance(refine, (bool, np.bool_)):
        raise ValueError("refine must be boolean")
    ratio_tol = _finite("ratio_tol", ratio_tol, positive=False)
    if ratio_tol < 0:
        raise ValueError("ratio_tol must be non-negative")
    g = _grid(name, grid)
    extra = {}
    if name == "dispersion":
        table = sweep(dispersion_cell, g, {},
                      refine_tol={"L_over_L0": ratio_tol, "L_over_Ls": ratio_tol},
                      refine=refine, axis_scale={"T": "log", "h": "log"}, max_cells=max_cells)
        table.outputs = [c for c in table.outputs if c not in ("deep", "shallow")]
        table.flags = ["deep", "shallow"]
        extra = {"g": G}
    elif name == "universal":
        tol = ratio_tol / 20.0
        table = sweep(universal_cell, g, {}, refine_tol={"L_over_L0": tol, "L_over_Ls": tol},
                      refine=refine, max_cells=max_cells)
        extra = {"g": G, "h_solved_m": 1.0}
    elif name == "current":
        table = sweep(current_cell, g, {}, flags=("blocked",),
                      refine_tol={"L_over_L_still": 5.0 * ratio_tol}, refine=refine,
                      axis_scale={"T": "log", "h": "log"}, max_cells=max_cells)
        extra = {"g": G, "current_profile": "uniform"}
    else:
        table = sweep(solvers_cell, g, {}, refine=False, max_cells=max_cells)
        extra = {"solvers": list(SOLVERS)}
    table.meta.update({"table": name, "function": _FUNCTIONS[name], "units": _UNITS[name],
                       "residual_tol": RESIDUAL_TOL, **extra})
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Mapping[str, Sequence[float]]]] = None) -> dict:
    """All four tables, keyed by name. ``grid`` maps a table name to its axis overrides."""
    caps = dict(MAX_CELLS)
    caps.update(_overrides("max_cells", max_cells, TABLES))
    grid = _overrides("grid", grid, TABLES)
    return {name: build_table(name, grid.get(name), refine=refine, max_cells=caps[name])
            for name in TABLES}


_ONE = 1.0 + 1e-15  # one ulp-level allowance on ratios that are <= 1 in exact arithmetic
ULP2 = 2.0 * 2.0 ** -52  # two units in the last place, relative


def _limit_rules(lo_s: str) -> list:
    """The deep- and shallow-water bounds that need only ``s`` (see module docstring)."""
    return [
        RowRule("deep limit: L/L0 >= tanh(s)",
                lambda r: r["L_over_L0"] >= math.tanh(r[lo_s]) * (1.0 - 1e-15),
                lambda r: f"L/L0 {r['L_over_L0']!r} tanh(s) {math.tanh(r[lo_s])!r}"),
        RowRule("shallow limit: L/Ls >= sqrt(1 - s/3) where s < 3",
                lambda r: r[lo_s] >= 3.0
                or r["L_over_Ls"] >= math.sqrt(1.0 - r[lo_s] / 3.0) * (1.0 - 1e-15),
                lambda r: f"L/Ls {r['L_over_Ls']!r} bound {math.sqrt(max(0.0, 1 - r[lo_s] / 3))!r}"),
        RowRule("0 < L/L0 <= 1", lambda r: 0.0 < r["L_over_L0"] <= _ONE,
                lambda r: repr(r["L_over_L0"])),
        RowRule("0 < L/Ls <= 1", lambda r: 0.0 < r["L_over_Ls"] <= _ONE,
                lambda r: repr(r["L_over_Ls"])),
        RowRule(f"residual <= {RESIDUAL_TOL:g}", lambda r: r["residual"] <= RESIDUAL_TOL,
                lambda r: repr(r["residual"])),
    ]


def _deep_blocking(r) -> bool:
    """The deep-water blocking bound on one ``current`` cell (see module docstring)."""
    U, T, h = r["U"], r["T"], r["h"]
    if U >= 0:
        return not r["blocked"]
    u_block = -G / (4.0 * TWO_PI / T)
    if U < u_block * (1.0 + 1e-9):
        return bool(r["blocked"])  # more opposing than deep-water blocking: blocked
    if U > u_block * (1.0 - 1e-6) and abs(U) <= math.sqrt(G / 40.0 * h):
        return not r["blocked"]  # blocking wave number deep: not blocked
    return True


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    if name == "dispersion":
        return [
            NoNaN(["k", "L", "c", "kh", "L_over_L0", "L_over_Ls", "residual"]),
            Monotone("k", "T", "non_increasing", rel_tol=0.0, name="k falls as T rises"),
            # In deep water k no longer depends on h; the solve then returns
            # omega^2 / g to within 2 ulp, so the h checks allow 2 ulp (ULP2).
            Monotone("k", "h", "non_increasing", rel_tol=ULP2, name="k falls as h rises"),
            Monotone("L", "T", "non_decreasing", rel_tol=0.0, name="L rises with T"),
            Monotone("L", "h", "non_decreasing", rel_tol=ULP2, name="L rises with h"),
            Monotone("L_over_L0", "h", "non_decreasing", rel_tol=1e-15,
                     name="L/L0 rises with h (to the deep limit)"),
            Monotone("L_over_L0", "T", "non_increasing", rel_tol=1e-15, name="L/L0 falls as T rises"),
            Monotone("L_over_Ls", "h", "non_increasing", rel_tol=1e-15, name="L/Ls falls as h rises"),
            Monotone("L_over_Ls", "T", "non_decreasing", rel_tol=1e-15,
                     name="L/Ls rises with T (to the shallow limit)"),
            *_limit_rules("s"),
        ]
    if name == "universal":
        return [
            NoNaN(["kh", "log10_kh", "L_over_L0", "L_over_Ls", "residual"]),
            Monotone("kh", "log10_s", "non_decreasing", rel_tol=0.0, name="kh rises with s"),
            Monotone("L_over_L0", "log10_s", "non_decreasing", rel_tol=1e-15,
                     name="L/L0 rises with s (to the deep limit)"),
            Monotone("L_over_Ls", "log10_s", "non_increasing", rel_tol=1e-15,
                     name="L/Ls falls as s rises (from the shallow limit)"),
            *_limit_rules("s"),
        ]
    if name == "current":
        def residual_ok(r):
            values = ("k", "L", "T_app", "sigma", "L_over_L_still", "residual", "sigma_error")
            if r["blocked"]:
                return all(math.isnan(r[key]) for key in values)
            return (all(math.isfinite(r[key]) for key in values)
                    and 0 <= r["residual"] <= RESIDUAL_TOL
                    and 0 <= r["sigma_error"] <= 1e-12 and r["sigma"] > 0)

        def period_ok(r):
            if r["blocked"]:
                return True
            if r["U"] > 0:
                return r["T_app"] > r["T"]
            if r["U"] < 0:
                return r["T_app"] < r["T"]
            return (abs(r["T_app"] - r["T"]) <= 1e-14 * r["T"]
                    and abs(r["k"] - r["k_still"]) <= 1e-12 * r["k_still"])

        blocked_num = "_blocked_num"
        return [
            NoNaN(["k_still"]),
            RowRule(f"(omega - kU)^2 = g k tanh(kh) to {RESIDUAL_TOL:g}", residual_ok,
                    lambda r: f"{r['residual']!r} {r['sigma_error']!r}"),
            Monotone("k", "U", "non_increasing", rel_tol=0.0,
                     name="k falls as U rises (following current lengthens)"),
            RowRule("T_app > T when U > 0, < T when U < 0, k = k_still at U = 0", period_ok,
                    lambda r: f"T_app {r['T_app']!r} T {r['T']!r} k {r['k']!r}"),
            _FlagMonotone("blocked", "U", "non_increasing", blocked_num,
                          name="blocking does not undo as U falls"),
            _FlagMonotone("blocked", "T", "non_increasing", blocked_num,
                          name="blocking does not undo as T falls"),
            RowRule("deep-water blocking bound U = -g/(4 omega)", _deep_blocking,
                    lambda r: f"U {r['U']!r} T {r['T']!r} h {r['h']!r} blocked {r['blocked']!r}"),
        ]
    if name == "solvers":
        rules = [NoNaN([f"k_{s}" for s in SOLVERS], name="every solver gives a finite k")]
        for s in SOLVERS:
            rules.append(RowRule(
                f"{s}: residual <= {RESIDUAL_TOL:g}",
                (lambda col: lambda r: r[col] <= RESIDUAL_TOL)(f"res_{s}"),
                (lambda col: lambda r: repr(r[col]))(f"res_{s}")))
        return rules
    raise ValueError(f"name must be one of {TABLES}, got {name!r}")


class _FlagMonotone(Monotone):
    """``Monotone`` on a boolean column, read as 0 or 1."""

    def __init__(self, flag: str, along: str, direction: str, column: str, *, name: str) -> None:
        super().__init__(column, along, direction, rel_tol=0.0, name=name)
        self.flag = flag

    def evaluate(self, table: Table):
        for r in table:
            r[self.output] = 1.0 if r[self.flag] else 0.0
        try:
            return super().evaluate(table)
        finally:
            for r in table:
                del r[self.output]


def _finite(name: str, value, *, positive: bool = True) -> float:
    try:
        return validate.positive(name, value) if positive else validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _check_wave_root(result: LookupResult, k: float, omega: float, h: float, g: float, U: float):
    # Bracket the rising branch of the absolute frequency. Reciprocal bounds
    # keep both k and L = 2 pi / k within 1% of the propagating solution.
    def frequency(q):
        return math.sqrt(g * q * math.tanh(q * h)) + U * q

    if result.trusted and not frequency(k / 1.01) <= omega <= frequency(k * 1.01):
        result.checks_failed.append("propagating wave root not bracketed within 1%")


def lookup_wave(table: Table, T: float, h: float, g: float = G) -> dict:
    """Wave number and wavelength from the ``universal`` table.

    Interpolates ``log10(k h)`` linearly in ``log10(omega^2 h / g)`` (exact
    in both limits, where ``k h`` is a power of ``s``). Returns ``k`` (rad/m),
    ``L`` (m), ``kh``, ``s`` and the :class:`LookupResult`. NumPy scalars are
    accepted; NaN, infinite, zero, negative and boolean inputs are refused.
    Check result.trusted before using k or L. A failed 1% dispersion check
    appears in result.checks_failed.
    """
    if not isinstance(table, Table) or table.meta.get("table") != "universal":
        raise ValueError("lookup_wave needs the 'universal' table")
    T, h, g = _finite("T", T), _finite("h", h), _finite("g", g)
    omega = TWO_PI / T
    s = omega * omega * h / g
    if not (math.isfinite(s) and s > 0.0):
        raise ValueError(f"omega^2 h / g = {s!r} is outside the floating-point range")
    res: LookupResult = lookup(table, {"log10_s": math.log10(s)}, ["log10_kh"])
    kh = 10.0 ** res.values["log10_kh"]
    k = _finite("k", kh / h)
    _check_wave_root(res, k, omega, h, g, 0.0)
    return {"k": k, "L": _finite("L", TWO_PI / k), "kh": kh, "s": s, "result": res}


def lookup_current(current: Table, universal: Table, U: float, T: float, h: float) -> dict:
    """Wave number on a uniform current from the ``current`` and ``universal`` tables.

    ``k = k_still / (L / L_still)``: the still-water k from :func:`lookup_wave`
    and the interpolated ratio, which is smoother than k itself. Returns ``k``,
    ``L`` and the :class:`LookupResult` of the current table; check its
    ``trusted`` status for blocking, clamping and the 1% dispersion check.
    """
    if not isinstance(current, Table) or current.meta.get("table") != "current":
        raise ValueError("lookup_current needs the 'current' table")
    U = _finite("U", U, positive=False)
    still = lookup_wave(universal, T, h)
    res: LookupResult = lookup(current, {"U": U, "T": float(T), "h": float(h)},
                               ["L_over_L_still"])
    res.outside_grid.extend(still["result"].outside_grid)
    if res.nan_outputs:
        return {"k": math.nan, "L": math.nan, "result": res}
    ratio = _finite("L_over_L_still", res.values["L_over_L_still"])
    k = _finite("k", still["k"] / ratio)
    _check_wave_root(res, k, TWO_PI / float(T), float(h), G, U)
    return {"k": k, "L": _finite("L", TWO_PI / k), "result": res}

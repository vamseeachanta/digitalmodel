"""Lookup table: free-span VIV onset and allowable span (DNV-RP-F105 screening).

The table sweeps the free-span package
(:mod:`digitalmodel.subsea.pipeline.free_span`; the code is called, not
re-implemented) over

* span length ``L_m`` from 2 to 400 m (log spaced),
* outside diameter ``od_m`` from 0.1 to 1.0 m, wall ``od_m / 20``,
* effective axial force ``S_kN`` from -2000 kN (compression) to +2000 kN,
* gap ratio ``e_D`` (gap to seabed over diameter) from 0 to 1.5,
* current ``Uc`` from 0 to 1.5 m/s and wave induced velocity ``Uw`` from 0 to 1 m/s,

with every other input at the :class:`PipeSpanInput` default (steel 7850 kg/m3,
E 207 GPa, contents 900 kg/m3, seawater 1025 kg/m3, damping 0.005 + 0.010,
no sag, the default safety and screening factors).

The boundary condition is categorical, so it is not an axis: every cell holds
the pinned-pinned (``_pp``), fixed-pinned (``_fp``) and fixed-fixed (``_ff``)
results side by side, and the invariants compare them.

Per boundary condition a cell holds

* ``stable``: the effective compression is below the Euler load at ``L_m``;
* ``fn``: natural frequency at ``L_m`` (in-line = cross-flow, as there is no sag);
* ``il_onset`` / ``cf_onset``: the module's onset flags at ``L_m`` (True where
  the span has buckled, as there is then no frequency);
* ``L_IL``, ``L_CF``, ``L_ax``, ``L_allow``: the module's span limits, which do
  not depend on ``L_m``; ``gov`` names the one that governs;
* ``pass``: ``L_m <= L_allow`` (span utilisation not above 1);
* ``il_screen`` / ``cf_screen``: the two screens evaluated directly at ``L_m``;
* ``L_IL_check`` / ``L_CF_check``: the same limits found independently here (a
  peak search for the in-line screen, the closed form for the cross-flow one).

The invariants are physical expectations of a free span:

1. the natural frequency falls as the span gets longer, rises with tension
   (falls with compression) and rises with the gap (less added mass);
2. a longer span never passes where a shorter one fails at the same flow, and
   onset never disappears as the span gets longer or the flow faster;
3. the allowable span does not grow with faster flow, nor shrink with tension
   or a larger gap;
4. no span that fails a screen lies below the allowable span, and the module's
   limits agree with the independent ones;
5. a cross-flow screen pass means no cross-flow onset;
6. fixed-fixed >= fixed-pinned >= pinned-pinned, for frequency and allowable span.

The span limits do not depend on ``L_m``, so :func:`build_allowable_table`
sweeps them on a denser five-axis grid (no ``L_m``; ``Uc`` from 0.05 m/s) and
refines where ``log10 L_allow`` moves by more than 0.02 between neighbours.
:func:`tangency_probes` adds rows at flow speeds where the in-line screen
fails only in a narrow window (regression case for #6261, fixed by #6433).
"""

from __future__ import annotations

import functools
import math
from numbers import Integral, Real
from typing import Optional, Sequence

import numpy as np

from digitalmodel.common.limits import within_limit
from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import Table, sweep
from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import (
    CRITERION_AXIAL,
    CRITERION_CROSS_FLOW,
    CRITERION_IN_LINE,
    CRITERION_NONE,
    SpanAllowableLength,
)
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
    SpanNaturalFrequency,
)
from digitalmodel.subsea.pipeline.free_span.span_onset_screening import (
    SpanOnsetScreening,
)

__all__ = [
    "BCS",
    "D_OVER_T",
    "FLAGS",
    "span_input",
    "free_span_cell",
    "independent_limits",
    "base_grid",
    "build_table",
    "free_span_invariants",
    "classify",
    "lookup_check",
]

BCS = {
    "pp": BoundaryConditionF105.PINNED_PINNED,
    "fp": BoundaryConditionF105.FIXED_PINNED,
    "ff": BoundaryConditionF105.FIXED_FIXED,
}
D_OVER_T = 20.0
LD_DIVISOR = 250.0  # the L/D divisor of the in-line screen, as the module states it
LD_FREQUENCY_LIMIT = 140.0  # reported, not applied: valid for L/D < 140 (README)
LIMIT_REL_TOL = 1e-6

_GOV = {
    CRITERION_IN_LINE: "IL",
    CRITERION_CROSS_FLOW: "CF",
    CRITERION_AXIAL: "axial",
    CRITERION_NONE: "none",
}

FLAGS = tuple(f"{name}_{k}" for k in BCS for name in ("pass", "il_onset", "cf_onset", "stable"))


def _scalar(name, value):
    """Validate before float coercion, including on custom grid axes."""
    if isinstance(value, (bool, np.timedelta64)) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number")
    try:
        x = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} is out of range") from exc
    if not math.isfinite(x) or not math.isfinite(x * x):
        raise ValueError(f"{name} must be finite and squareable")
    if name in ("L_m", "od_m") and (x <= 0 or x * x == 0):
        raise ValueError(f"{name} must be positive")
    if name == "od_m" and not 0 < x * x * x * x * 207e9 < math.inf:
        raise ValueError("od_m is outside the stiffness calculation range")
    if name in ("Uc", "Uw", "e_D") and x < 0:
        raise ValueError(f"{name} must be non-negative")
    return x


def _inputs(od, force, gap, current, wave):
    return (_scalar("od_m", od), _scalar("S_kN", force), _scalar("e_D", gap),
            _scalar("Uc", current), _scalar("Uw", wave))


def span_input(L_m, od_m, S_kN, e_D, Uc, Uw, bc=BoundaryConditionF105.PINNED_PINNED):
    """The :class:`PipeSpanInput` of one cell (wall = OD / 20, other inputs default)."""
    od, S_kN, e_D, Uc, Uw = _inputs(od_m, S_kN, e_D, Uc, Uw)
    if not isinstance(bc, BoundaryConditionF105):
        raise ValueError("bc must be a BoundaryConditionF105")
    return PipeSpanInput(
        od_m=od,
        wt_m=od / D_OVER_T,
        span_length_m=_scalar("L_m", L_m),
        current_velocity_ms=Uc,
        wave_velocity_ms=Uw,
        seabed_gap_m=e_D * od,
        effective_axial_force_N=S_kN * 1e3,
        bc=bc,
    )


@functools.lru_cache(maxsize=65536, typed=True)  # bounded: lookup_check calls it at any point
def _section(od_m: float, e_D: float) -> tuple[float, float]:
    """(EI, m_e) from the module, at zero axial force (neither depends on it)."""
    res = SpanNaturalFrequency(span_input(10.0, od_m, 0.0, e_D, 0.0, 0.0)).compute()
    return res.EI_Nm2, res.m_effective_kgm


@functools.lru_cache(maxsize=524288, typed=True)
def _onset_constants(od_m: float, e_D: float) -> tuple[float, float, float]:
    """(Ks, Vr_onset_IL, Vr_onset_CF) from the module's onset screening.

    None of the three depends on span length, axial force, flow or support
    (Ks from m_e, damping and D; the onset velocities from Ks and the gap), so
    they are taken at zero axial force, where every span is stable. A row
    whose supports have buckled still gets them.
    """
    inp = span_input(10.0 * od_m, od_m, 0.0, e_D, 0.0, 0.0)
    _, m_e = _section(od_m, e_D)
    scr = SpanOnsetScreening(inp, 1.0, 1.0, m_e)
    Ks = scr.stability_parameter()
    return Ks, scr.il_onset_velocity(Ks), scr.cf_onset_velocity()


@functools.lru_cache(maxsize=524288, typed=True)
def _module_limits(od_m, S_kN, e_D, Uc, Uw, key) -> dict:
    """The module's span limits for one boundary condition (independent of L)."""
    if key not in BCS:
        raise ValueError("key must be pp, fp or ff")
    inp = span_input(10.0, od_m, S_kN, e_D, Uc, Uw, BCS[key])
    try:
        lim = SpanAllowableLength(inp, 0.0).limits()
    except ValueError as exc:  # the screen fails at a span of 0.1 D
        return {"L_IL": 0.0, "L_CF": 0.0, "L_ax": math.nan, "L_allow": 0.0,
                "gov": "no_span", "error": str(exc)}
    if Uc + Uw > 0 and S_kN >= 0 and math.isinf(lim.cross_flow_m):
        raise ValueError("positive flow has a cross-flow limit beyond the module search range")
    return {"L_IL": lim.in_line_m, "L_CF": lim.cross_flow_m, "L_ax": lim.axial_m,
            "L_allow": lim.allowable_m, "gov": _GOV.get(lim.criterion, lim.criterion),
            "error": ""}


def _euler_factor(key: str) -> float:
    """k in P_E = k EI / L^2, from the Euler end conditions (not from the module)."""
    if key not in BCS:
        raise ValueError("key must be pp, fp or ff")
    if key == "pp":
        return math.pi**2
    if key == "ff":
        return 4.0 * math.pi**2
    lo, hi = math.pi, 1.5 * math.pi  # fixed-pinned: first root of tan q = q
    for _ in range(80):
        mid = 0.5 * (lo + hi)
        if math.sin(mid) - mid * math.cos(mid) > 0.0:
            lo = mid
        else:
            hi = mid
    return (0.5 * (lo + hi)) ** 2


# The module's C1 values (pinned-pinned 9.87, not pi^2), so that the check
# compares the search, not a 0.004 % rounding of the coefficient. See README.
_C1 = {"pp": 9.87, "fp": 15.42, "ff": 22.4}


def independent_limits(od_m, S_kN, e_D, Uc, Uw, key) -> dict:
    """In-line and cross-flow span limits found here, not by the module's search.

    Cross-flow: ``fn(L) / gamma_CF = U / (V_CF D)`` solved in closed form for
    ``x = 1/L^2``: ``a^2 (x^2 + s x) = T^2`` with ``a = C1/(2 pi) sqrt(EI/m_e)``,
    ``s = S/(k EI)`` and ``T = gamma_CF U / (V_CF D)``.
    In-line: ``fn(L) / gamma_IL < U gamma_on_IL / D (1 - L/(250 D))`` first
    located from the peak demand/capacity ratio and bisection. Both are capped by the
    Euler length when there is compression.
    """
    if not isinstance(key, str) or key not in BCS:
        raise ValueError("key must be pp, fp or ff")
    inp = span_input(10.0, od_m, S_kN, e_D, Uc, Uw, BCS[key])
    e_D = float(e_D)  # keep the proximity factor and root out of half precision
    EI, m_e = _section(inp.od_m, e_D)
    D, U, S = inp.od_m, inp.current_velocity_ms + inp.wave_velocity_ms, inp.effective_axial_force_N
    k = _euler_factor(key)
    a = _C1[key] / (2.0 * math.pi) * math.sqrt(EI / m_e)
    s = S / (k * EI)
    L_ax = math.sqrt(k * EI / -S) if S < 0 else math.inf

    def fn(L):
        axial = 1.0 + s * L * L
        return a / (L * L) * math.sqrt(axial) if axial > 0 else 0.0

    if U <= 0.0:
        return {"L_IL_check": math.inf, "L_CF_check": math.inf}
    psi = 1.0 if e_D >= 0.8 else 0.2 * (4.0 + 1.25 * e_D)
    v_cf = 3.0 * psi / inp.gamma_on_CF
    T = inp.gamma_CF * U / (v_cf * D)
    # Rationalise the small positive root under tension, where subtraction
    # of nearly equal terms would otherwise give x = 0 at small flows.
    root = math.hypot(s, 2 * T / a)
    L_cf = (math.sqrt(0.5 * (root + s)) * a / T if s > 0
            else 1 / math.sqrt(0.5 * (root - s)))
    L_cf = min(L_cf, L_ax)

    demand = U * inp.gamma_on_IL / D
    cap = min(LD_DIVISOR * D, L_ax)

    def margin(L):
        return fn(L) / inp.gamma_IL - demand * (1.0 - L / (LD_DIVISOR * D))

    L_il = math.inf
    lo = 0.1 * D
    if margin(lo) < 0.0:
        return {"L_IL_check": 0.0, "L_CF_check": L_cf}
    # Demand/capacity is proportional to u²(1-u)/sqrt(1+b u²),
    # u = L/(250 D). Its first maximum can hide between any two
    # scan points. Bracket it using the sign of its derivative.
    c = LD_DIVISOR * D
    b = s * c * c

    def slope(u):
        return 2 - 3 * u + b * u * u * (1 - 2 * u)

    # The slope numerator is positive up to 1/2. For b < -1 it
    # can turn back up before buckling, so stop at its minimum.
    left = 0.5
    right = 1.0 if b >= -1 else min(cap / c, (1 + math.sqrt(1 - 18 / b)) / 6)
    hi = cap
    if right > left and slope(right) <= 0:
        for _ in range(52):
            mid = (left + right) / 2
            if slope(mid) > 0:
                left = mid
            else:
                right = mid
        peak = c * right
        # Equality at tangency alone is not a failing window.
        if margin(peak) < -1e-15 * demand:
            hi = peak
        else:
            lo = peak
    if hi > lo and margin(hi) < 0:
        for _ in range(60):
            mid = (lo + hi) / 2
            if margin(mid) < 0:
                hi = mid
            else:
                lo = mid
        L_il = lo
    return {"L_IL_check": L_il, "L_CF_check": L_cf}


# Cache only validated scalar coordinates from the two cell builders.
_cached_limits = functools.lru_cache(maxsize=524288, typed=True)(independent_limits)


def _stable(nf, length, force_kN, EI, key):
    # Dividing by L² can move exact equality one ulp onto the stable side.
    if force_kN >= 0:
        return nf.is_axially_stable
    euler_length = math.sqrt(_euler_factor(key) * EI / (-force_kN * 1e3))
    # The solver reports an axial limit just 1e-12 below Euler. A relative
    # tolerance on length would discard that valid point along with equality.
    margin_m = euler_length - length
    return nf.is_axially_stable and margin_m > 0.0


def free_span_cell(L_m, od_m, S_kN, e_D, Uc, Uw) -> dict:
    """One table cell: frequency, onset and span limits for the three supports."""
    L_m = _scalar("L_m", L_m)
    od_m, S_kN, e_D, Uc, Uw = _inputs(od_m, S_kN, e_D, Uc, Uw)
    EI, m_e = _section(od_m, e_D)
    U = Uc + Uw
    Ks, v_il, v_cf = _onset_constants(od_m, e_D)
    # The product can round one ulp above an exact decimal boundary span.
    boundary = math.nextafter(LD_FREQUENCY_LIMIT * od_m, -math.inf)
    row = {"L_over_D": L_m / od_m, "beyond_L_D_140": L_m >= boundary,
           "EI_Nm2": EI, "m_e_kgm": m_e, "U": U,
           "wave_check_required": U > 0.0 and Uc <= 2 * Uw,
           "Ks": Ks, "Vr_onset_IL": v_il, "Vr_onset_CF": v_cf}
    for key, bc in BCS.items():
        inp = span_input(L_m, od_m, S_kN, e_D, Uc, Uw, bc)
        nf = SpanNaturalFrequency(inp)
        stable = _stable(nf, L_m, S_kN, EI, key)
        if stable:
            fn = nf.compute().fn_IL_hz
            scr = SpanOnsetScreening(inp, fn, fn, m_e).screening_flags()
            Ur, il_on, cf_on = scr.Ur_IL, scr.il_viv_onset, scr.cf_viv_onset
        else:
            fn, Ur, il_on, cf_on = math.nan, math.nan, True, True
        lim = _module_limits(od_m, S_kN, e_D, Uc, Uw, key)
        chk = _cached_limits(od_m, S_kN, e_D, Uc, Uw, key)
        if not stable:
            il_screen = cf_screen = False  # a buckled span passes no screen, at any flow
        else:
            psi = 1.0 if e_D >= 0.8 else 0.2 * (4.0 + 1.25 * e_D)
            il_demand = U * inp.gamma_on_IL / od_m * (1 - L_m / (LD_DIVISOR * od_m))
            cf_demand = U / (3.0 * psi / inp.gamma_on_CF * od_m)
            il_screen = within_limit(il_demand, fn / inp.gamma_IL)
            cf_screen = within_limit(cf_demand, fn / inp.gamma_CF)
        row.update({
            f"stable_{key}": stable,
            f"fn_{key}": fn,
            f"Ur_{key}": Ur,
            f"il_onset_{key}": il_on,
            f"cf_onset_{key}": cf_on,
            f"L_IL_{key}": lim["L_IL"],
            f"L_CF_{key}": lim["L_CF"],
            f"L_ax_{key}": lim["L_ax"],
            f"L_allow_{key}": lim["L_allow"],
            f"gov_{key}": lim["gov"],
            f"pass_{key}": L_m <= lim["L_allow"],
            f"il_screen_{key}": il_screen,
            f"cf_screen_{key}": cf_screen,
            f"L_IL_check_{key}": chk["L_IL_check"],
            f"L_CF_check_{key}": chk["L_CF_check"],
        })
    return row


def _log_axis(lo: float, hi: float, n: int) -> list:
    a, b = math.log10(lo), math.log10(hi)
    return [round(10 ** (a + (b - a) * i / (n - 1)), 12) for i in range(n)]


def base_grid() -> dict:
    """The base grid of the full table (77,760 cells before refinement)."""
    return {
        "L_m": _log_axis(2.0, 400.0, 12),
        "od_m": [0.1, 0.2, 0.3, 0.5, 0.75, 1.0],
        "S_kN": [-2000.0, -1000.0, -500.0, -200.0, 0.0, 200.0, 500.0, 1000.0, 2000.0],
        "e_D": [0.0, 0.2, 0.5, 0.8, 1.5],
        "Uc": [0.0, 0.1, 0.3, 0.6, 1.0, 1.5],
        "Uw": [0.0, 0.2, 0.5, 1.0],
    }


def _axis(name, values):
    # Iterating bytes would turn text into integer character codes.
    if isinstance(values, (str, bytes, bytearray)):
        raise ValueError(f"{name} must be a numeric sequence")
    try:
        return [_scalar(name, x) for x in values]
    except TypeError as exc:
        raise ValueError(f"{name} must be a numeric sequence") from exc


def _grid(grid, default, refine, max_cells, max_passes):
    if not isinstance(refine, bool):
        raise ValueError("refine must be boolean")
    for name, n, minimum in (("max_cells", max_cells, 1), ("max_passes", max_passes, 0)):
        if isinstance(n, (bool, np.timedelta64)) or not isinstance(n, Integral) or n < minimum:
            raise ValueError(f"{name} must be an integer >= {minimum}")
    if grid is None:
        return default
    if not isinstance(grid, dict) or grid.keys() != default.keys():
        raise ValueError(f"grid must have axes {list(default)}")
    return {k: _axis(k, values) for k, values in grid.items()}


def build_table(
    grid: Optional[dict] = None,
    *,
    refine: bool = True,
    max_cells: int = 150_000,
    max_passes: int = 6,
    flags: Sequence[str] = FLAGS,
) -> Table:
    """Sweep the cell function (default: the full grid, refined at flag flips)."""
    table = sweep(
        free_span_cell,
        _grid(grid, base_grid(), refine, max_cells, max_passes),
        flags=flags,
        refine=refine,
        axis_scale={"L_m": "log", "od_m": "log"},
        max_cells=max_cells,
        max_passes=max_passes,
    )
    table.meta.update({
        "function": "digitalmodel.subsea.pipeline.free_span "
                    "(SpanNaturalFrequency, SpanOnsetScreening, SpanAllowableLength)",
        "wall": "od_m / 20",
        "other_inputs": "PipeSpanInput defaults",
        "boundary_conditions": {k: v.value for k, v in BCS.items()},
        "lookup_check": LOOKUP_CHECK,
    })
    return table


# Interpolated span limits that the generic lookup cannot judge from flags.
LOOKUP_CHECK = "digitalmodel.lookup.free_span:lookup_check"


def _limit_columns() -> dict:
    """Every column that holds a span length: (support, screens it must pass, unit)."""
    out = {}
    for k in BCS:
        for n in ("IL", "IL_check"):
            out[f"L_{n}_{k}"] = (k, ("IL",), "m")
        for n in ("CF", "CF_check"):
            out[f"L_{n}_{k}"] = (k, ("CF",), "m")
        out[f"L_allow_{k}"] = (k, ("IL", "CF"), "m")
        out[f"L_allow_over_D_{k}"] = (k, ("IL", "CF"), "D")
        out[f"log10_L_allow_{k}"] = (k, ("IL", "CF"), "log10")
        out[f"L_ax_{k}"] = (k, (), "m")
    return out


_LIMIT_COLUMNS = _limit_columns()


def _as_length(value, unit: str, od_m: float) -> float:
    """The span length in metres of a column value, NaN if it is not a number."""
    if isinstance(value, (bool, np.timedelta64)) or not isinstance(value, Real):
        return math.nan
    try:
        v = float(value)
    except (TypeError, ValueError, OverflowError):
        return math.nan
    if unit == "D":
        return v * od_m
    if unit == "log10":
        try:
            return 10.0 ** v
        except OverflowError:
            return math.nan
    return v


def lookup_check(point: dict, values: dict) -> list:
    """Reasons not to trust interpolated span lengths at ``point``.

    Interpolating a span limit across the grid can overshoot the limit at the
    requested inputs: the limits are curves in force, flow and diameter, and a
    straight chord between two nodes can lie above them (review round 2,
    point 1; round 3, points 1 and 2). Every interpolated length column, in
    any representation (metres, ``L/D``, ``log10``, and the axial limit), is
    converted to metres and tested at the requested inputs:

    * with the module's stability test (``SpanNaturalFrequency.is_axially_stable``),
      when there is compression;
    * against the in-line and/or cross-flow limits found directly at the point
      by :func:`independent_limits` (peak demand/capacity ratio and
      bisection; the cross-flow limit in closed form), to ``LIMIT_REL_TOL``.
      An allowable length must pass both screens, an in-line limit the in-line
      one and a cross-flow limit the cross-flow one. A length that equals a
      limit to the tolerance passes, so a lookup at a node stays trusted.

    A failure names the column; call the module there.
    """
    od, S, e, Uc, Uw = _inputs(*(point[a] for a in ("od_m", "S_kN", "e_D", "Uc", "Uw")))
    direct: dict = {}
    out = []
    if "L_m" in point:
        # Agreement of all corners cannot exclude a failure inside the cell.
        row = free_span_cell(**point)
        for col, value in values.items():
            if isinstance(row.get(col), bool) and value is not None and value != row[col]:
                out.append(f"{col} differs from the direct decision at this point")
    for col, (key, screens, unit) in _LIMIT_COLUMNS.items():
        if col not in values:
            continue
        L = _as_length(values[col], unit, od)
        if math.isnan(L) or L < 0 or (L == 0 and unit == "log10"):
            out.append(f"{col} is not a valid length")
            continue
        if L == 0:
            continue  # no span allowed
        if S < 0.0:
            if math.isfinite(L):
                nf = SpanNaturalFrequency(span_input(L, od, S, e, Uc, Uw, BCS[key]))
                stable = _stable(nf, L, S, _section(od, e)[0], key)
            else:
                # An infinite in-line or cross-flow limit means "no such screen" (no
                # flow) and is judged by the screens below; an infinite allowable or
                # axial length under compression is past the Euler length.
                stable = len(screens) == 1
            if not stable:
                out.append(f"{col} = {L:.6g} m is at or beyond the Euler length at this point")
                continue
        if not screens:
            continue
        if key not in direct:
            direct[key] = independent_limits(od, S, e, Uc, Uw, key)
        for scr in screens:
            lim = direct[key][f"L_{scr}_check"]
            if L > lim * (1.0 + LIMIT_REL_TOL):
                out.append(f"{col} = {L:.6g} m fails the {scr} screen at this point "
                           f"(direct limit {lim:.6g} m)")
                break
    return out


# ---------------------------------------------------------------------------
# Allowable-span table: the limits do not depend on L, so a denser 5-axis grid
# ---------------------------------------------------------------------------
ALLOWABLE_FLAGS = tuple(f"il_governs_{k}" for k in BCS)
LOG_FLOOR_M = 1e-3


def allowable_cell(od_m, S_kN, e_D, Uc, Uw) -> dict:
    """Span limits of the three supports (module and independent check)."""
    od_m, S_kN, e_D, Uc, Uw = _inputs(od_m, S_kN, e_D, Uc, Uw)
    EI, m_e = _section(od_m, e_D)
    U = Uc + Uw
    row = {"EI_Nm2": EI, "m_e_kgm": m_e, "U": U,
           "wave_check_required": U > 0.0 and Uc <= 2 * Uw}
    for key in BCS:
        lim = _module_limits(od_m, S_kN, e_D, Uc, Uw, key)
        chk = _cached_limits(od_m, S_kN, e_D, Uc, Uw, key)
        la = lim["L_allow"]
        row.update({
            f"L_IL_{key}": lim["L_IL"],
            f"L_CF_{key}": lim["L_CF"],
            f"L_ax_{key}": lim["L_ax"],
            f"L_allow_{key}": la,
            f"L_allow_over_D_{key}": la / od_m,
            f"log10_L_allow_{key}": math.log10(max(la, LOG_FLOOR_M)),
            f"gov_{key}": lim["gov"],
            f"il_governs_{key}": lim["gov"] == "IL",
            f"L_IL_check_{key}": chk["L_IL_check"],
            f"L_CF_check_{key}": chk["L_CF_check"],
        })
    return row


def allowable_grid() -> dict:
    """Base grid of the allowable-span table (Uc from 0.05 m/s, so U > 0 everywhere)."""
    return {
        "od_m": _log_axis(0.1, 1.0, 8),
        "S_kN": [-2000.0, -1500.0, -1000.0, -700.0, -500.0, -300.0, -100.0, 0.0,
                 100.0, 300.0, 500.0, 1000.0, 2000.0],
        "e_D": [0.0, 0.1, 0.2, 0.4, 0.6, 0.8, 1.5],
        "Uc": [0.05, 0.1, 0.15, 0.2, 0.3, 0.4, 0.5, 0.6, 0.8, 1.0, 1.25, 1.5],
        "Uw": [0.0, 0.1, 0.2, 0.35, 0.5, 0.75, 1.0],
    }


def build_allowable_table(
    grid: Optional[dict] = None,
    *,
    refine: bool = True,
    max_cells: int = 150_000,
    max_passes: int = 6,
    log_tol: float = 0.02,
) -> Table:
    """Sweep :func:`allowable_cell`; refine where log10 L_allow moves by more than ``log_tol``
    between neighbours or the governing screen changes to or from in-line."""
    log_tol = _scalar("log_tol", log_tol)
    if log_tol < 0:
        raise ValueError("log_tol must be non-negative")
    table = sweep(
        allowable_cell,
        _grid(grid, allowable_grid(), refine, max_cells, max_passes),
        flags=ALLOWABLE_FLAGS,
        refine_tol={f"log10_L_allow_{k}": log_tol for k in BCS},
        refine=refine,
        axis_scale={"od_m": "log", "Uc": "log"},
        max_cells=max_cells,
        max_passes=max_passes,
    )
    table.meta.update({
        "function": "digitalmodel.subsea.pipeline.free_span.span_allowable_length."
                    "SpanAllowableLength.limits",
        "wall": "od_m / 20",
        "other_inputs": "PipeSpanInput defaults",
        "boundary_conditions": {k: v.value for k, v in BCS.items()},
        "lookup_check": LOOKUP_CHECK,
    })
    return table


def allowable_invariants(with_axes: bool = True) -> list:
    """Invariants of the allowable-span table."""
    out = [RowRule("no NaN limit", _no_nan_limit), _bc_order("L_allow")]
    for k in BCS:
        out += [r for r in _rules_for(k) if "limit agrees" in r.name]
    if not with_axes:
        return out
    for k in BCS:
        la = f"L_allow_{k}"
        out += [
            Monotone(la, "Uc", "non_increasing", name=f"L_allow falls with Uc {k}"),
            Monotone(la, "Uw", "non_increasing", name=f"L_allow falls with Uw {k}"),
            Monotone(la, "S_kN", "non_decreasing", name=f"L_allow rises with tension {k}"),
            Monotone(la, "e_D", "non_decreasing", name=f"L_allow rises with gap {k}"),
        ]
    return out


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
def _close(a: float, b: float) -> bool:
    if math.isinf(a) or math.isinf(b):
        return a == b
    return abs(a - b) <= LIMIT_REL_TOL * max(abs(a), abs(b), 1e-12)


def _rules_for(key: str) -> list:
    def no_failing_span_below(r):
        failed = not (r[f"il_screen_{key}"] and r[f"cf_screen_{key}"])
        return not (failed and r[f"pass_{key}"])

    def il_agrees(r):
        return r[f"gov_{key}"] == "no_span" or _close(r[f"L_IL_{key}"], r[f"L_IL_check_{key}"])

    def cf_agrees(r):
        return r[f"gov_{key}"] == "no_span" or _close(r[f"L_CF_{key}"], r[f"L_CF_check_{key}"])

    def cf_pass_no_onset(r):
        return not (r[f"stable_{key}"] and r[f"cf_screen_{key}"] and r[f"cf_onset_{key}"]
                    and r["U"] > 0.0)

    def stable_has_fn(r):
        return not r[f"stable_{key}"] or math.isfinite(r[f"fn_{key}"])

    def buckled_fails_screens(r):
        return r[f"stable_{key}"] or not (r[f"il_screen_{key}"] or r[f"cf_screen_{key}"])

    def d_below(r):
        return (f"L {r['L_m']:.6g} m <= L_allow {r[f'L_allow_{key}']:.6g} m but il_screen "
                f"{r[f'il_screen_{key}']}, cf_screen {r[f'cf_screen_{key}']}")

    def d_il(r):
        return f"L_IL {r[f'L_IL_{key}']:.9g} vs check {r[f'L_IL_check_{key}']:.9g}"

    def d_cf(r):
        return f"L_CF {r[f'L_CF_{key}']:.9g} vs check {r[f'L_CF_check_{key}']:.9g}"

    return [
        RowRule(f"no failing span below allowable {key}", no_failing_span_below, d_below),
        RowRule(f"in-line limit agrees {key}", il_agrees, d_il),
        RowRule(f"cross-flow limit agrees {key}", cf_agrees, d_cf),
        RowRule(f"cross-flow pass means no onset {key}", cf_pass_no_onset),
        RowRule(f"stable span has a frequency {key}", stable_has_fn),
        RowRule(f"buckled span fails both screens {key}", buckled_fails_screens),
    ]


def _no_nan_limit(r) -> bool:
    """No NaN span limit; +inf is allowed only where no screen applies."""
    for k in BCS:
        v = r[f"L_allow_{k}"]
        if math.isnan(v) or (math.isinf(v) and r[f"gov_{k}"] != "none"):
            return False
    return True


def _bc_order(column: str):
    def ok(r):
        a, b, c = (r[f"{column}_{k}"] for k in ("pp", "fp", "ff"))
        vals = [v for v in (a, b, c)]
        if any(isinstance(v, float) and math.isnan(v) for v in vals):
            return True
        return within_limit(a, b) and within_limit(b, c)

    def describe(r):
        return ", ".join(f"{k} {r[f'{column}_{k}']:.6g}" for k in ("pp", "fp", "ff"))

    return RowRule(f"{column} pp <= fp <= ff", ok, describe)


def free_span_invariants(with_axes: bool = True) -> list:
    """The declared free-span invariants (``with_axes=False`` keeps the per-cell rules)."""
    out = [RowRule("no NaN limit", _no_nan_limit),
           NoNaN(["EI_Nm2", "m_e_kgm", "Ks", "Vr_onset_IL", "Vr_onset_CF"]),
           _bc_order("fn"), _bc_order("L_allow")]
    for k in BCS:
        out += _rules_for(k)
    if not with_axes:
        return out
    for k in BCS:
        fn, ok, la = f"fn_{k}", f"pass_{k}", f"L_allow_{k}"
        out += [
            Monotone(fn, "L_m", "non_increasing", name=f"fn falls with L {k}"),
            Monotone(fn, "S_kN", "non_decreasing", name=f"fn rises with tension {k}"),
            Monotone(fn, "e_D", "non_decreasing", name=f"fn rises with gap {k}"),
            Monotone(ok, "L_m", "non_increasing", name=f"longer span never passes {k}"),
            Monotone(ok, "Uc", "non_increasing", name=f"faster current never passes {k}"),
            Monotone(ok, "Uw", "non_increasing", name=f"faster wave never passes {k}"),
            Monotone(f"il_onset_{k}", "L_m", "non_decreasing", name=f"IL onset kept with L {k}"),
            Monotone(f"cf_onset_{k}", "L_m", "non_decreasing", name=f"CF onset kept with L {k}"),
            Monotone(f"cf_onset_{k}", "Uc", "non_decreasing", name=f"CF onset kept with Uc {k}"),
            Monotone(f"il_onset_{k}", "Uc", "non_decreasing", name=f"IL onset kept with Uc {k}"),
            Monotone(la, "Uc", "non_increasing", name=f"L_allow falls with Uc {k}"),
            Monotone(la, "Uw", "non_increasing", name=f"L_allow falls with Uw {k}"),
            Monotone(la, "S_kN", "non_decreasing", name=f"L_allow rises with tension {k}"),
            Monotone(la, "e_D", "non_decreasing", name=f"L_allow rises with gap {k}"),
        ]
    return out


def il_tangency_speed(od_m: float, e_D: float, key: str) -> float:
    """Flow speed at which the in-line screen margin just touches zero (S = 0).

    With ``u = L/(250 D)`` the margin is ``B (alpha/u^2 - (1 - u))`` where
    ``alpha = (a/gamma_IL) / (B (250 D)^2)`` and ``B = U gamma_on_IL / D``. Its
    minimum is ``1.5 (2 alpha)^(1/3) - 1``, zero at ``alpha = 4/27`` and
    ``u = 2/3``. Just above that speed (alpha just below 4/27) the failing
    window is narrow; below it there is none.
    """
    if not isinstance(key, str) or key not in BCS:
        raise ValueError("key must be pp, fp or ff")
    inp = span_input(10.0, od_m, 0.0, e_D, 0.0, 0.0, BCS[key])
    EI, m_e = _section(float(od_m), float(e_D))
    a = _C1[key] / (2.0 * math.pi) * math.sqrt(EI / m_e)
    c = LD_DIVISOR * inp.od_m
    return (a / inp.gamma_IL) / ((4.0 / 27.0) * inp.gamma_on_IL / inp.od_m * c * c)


def tangency_probes(od_values, e_values, n: int = 401, rel: float = 2e-6) -> list:
    """Rows near the in-line tangency speed, for each OD, gap and support (S = 0, Uw = 0).

    ``n`` speeds per case from ``(1 - rel (n-1)/2)`` to ``(1 + rel (n-1)/2)``
    times the tangency speed.
    """
    od_values, e_values = _axis("od_m", od_values), _axis("e_D", e_values)
    if not od_values or not e_values:
        raise ValueError("probe axes cannot be empty")
    if isinstance(n, (bool, np.timedelta64)) or not isinstance(n, Integral) or n < 1:
        raise ValueError("n must be a positive integer")
    rel = _scalar("rel", rel)
    if rel <= 0 or rel * (n - 1) >= 2:
        raise ValueError("rel must be positive and keep all speeds positive")
    rows = []
    for key in BCS:
        for od in od_values:
            for e in e_values:
                u0 = il_tangency_speed(od, e, key)
                for i in range(n):
                    U = u0 * (1.0 + (i - (n - 1) / 2) * rel)
                    lim = _module_limits.__wrapped__(od, 0.0, e, U, 0.0, key)
                    chk = independent_limits(od, 0.0, e, U, 0.0, key)
                    rows.append({"bc": key, "od_m": od, "e_D": e, "Uc": U,
                                 "U_over_tangency": U / u0, **lim, **chk})
    return rows


def classify(violation, table: Table) -> str:
    """Known cause of a violation, or ``"unexplained"``.

    ``il_window_missed``: the module's in-line limit is longer than the
    independent one (possibly ``inf``). This was the symptom in #6261.
    The cause of any new disagreement requires investigation.
    """
    if violation.invariant.startswith("in-line limit agrees"):
        key = violation.invariant.rsplit(" ", 1)[-1]
        row = table[table.index[table.key(violation.cells[0])]]
        if row[f"L_IL_{key}"] > row[f"L_IL_check_{key}"]:
            return "il_window_missed"
    return "unexplained"

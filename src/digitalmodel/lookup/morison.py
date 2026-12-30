"""Lookup tables: Morison wave and current loads on a member or pipe (P14 module 19).

Each cell calls the module code and repeats no load formula:

* :func:`digitalmodel.wave_loads.loads.morison_member_load` (base shear and
  seabed overturning moment, maxima over the wave cycle) and
  :func:`~digitalmodel.wave_loads.loads.line_load` (force per metre at one
  elevation and phase), with the wave from the module's own chain:
  :func:`~digitalmodel.wave_loads.theory.apparent_period` (Doppler shift by
  the current), :func:`~digitalmodel.wave_loads.theory.select_theory` (chart)
  and :func:`~digitalmodel.wave_loads.theory.make_wave` (Airy with Wheeler
  stretching, or stream function), as in
  :func:`digitalmodel.wave_loads.codes.evaluate`;
* :func:`digitalmodel.wind_energy.waves.morison_pile_load` (a second, Airy-only
  pile load function);
* :func:`digitalmodel.subsea.on_bottom_stability.simplified.hydrodynamic_loads`,
  the function the Deckhand tool ``morison_pipe_loads`` is ported from.

Tables (see ``docs/lookup/morison/README.md``):

``member_u<c>``
    Peak base shear and overturning moment on a vertical member, D = 1 m,
    over wave height, period and water depth, one table per uniform in-line
    current ``c`` (0 to 2 m/s, following the wave). Columns: drag only
    (Cd 1, Cm 0), inertia only (Cd 0, Cm 1), and two coefficient pairs.
``coeff_<case>``
    The same loads over diameter, Cd and Cm for three fixed sea states.
``elevation_u<c>``
    Peak force per metre at an elevation z/d (seabed -1 to still water 0)
    over height, period and depth, one table per current.
``pile``
    :func:`morison_pile_load` (Airy, Wheeler) over height, period, depth and
    diameter, beside the ``wave_loads`` Airy result for the same wave.
``instant``
    :func:`hydrodynamic_loads` over diameter, velocity, acceleration, Cd, Cm
    and Cl (instantaneous, signed, per metre).

Invariants (the owner's three, plus bookkeeping): inertia rises with D^2 and
drag with D; a larger wave never lowers a peak load; the peak total load is at
least the peak of each term; no NaN outside breaking, non-converged or
refused cells.

Inputs: the cell functions and :func:`lookup_load` take ``int``, ``float``
and NumPy integer or floating scalars, and refuse ``bool``, ``numpy.bool_``,
``None``, text and other NumPy scalars (``numpy.timedelta64``,
``numpy.datetime64``) with ``ValueError``; see :func:`lookup_load` for the full
accepted domain.
"""

from __future__ import annotations

import math
import numbers
import warnings
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.common import validate
from digitalmodel.current_loads.codes import PROFILE_RULES
from digitalmodel.lookup.invariants import Invariant, Monotone, NoNaN, RowRule, Violation
from digitalmodel.lookup.table import LookupResult, Table, _num, lookup, sweep
from digitalmodel.subsea.on_bottom_stability.simplified import hydrodynamic_loads
from digitalmodel.wave_loads.loads import RHO_SEAWATER, _current_lookup, line_load, morison_member_load
from digitalmodel.wave_loads.theory import (ORDER_TAIL_LIMIT, StreamFunctionOrderWarning, apparent_period,
                                            make_wave, select_theory)
from digitalmodel.wind_energy.waves import morison_pile_load

__all__ = [
    "CURRENTS",
    "COEFF_CASES",
    "COMBOS",
    "AXES",
    "MAX_CELLS",
    "N_PHASE",
    "Scaling",
    "wave_state",
    "member_cell",
    "coeff_cell",
    "elevation_cell",
    "pile_cell",
    "instant_cell",
    "table_names",
    "build_table",
    "invariants",
    "PROBES",
    "KNOWN_CAUSES",
    "KNOWN_BREAKS",
    "range_probes",
    "lookup_load",
]

#: Phases per wave cycle. ``morison_member_load`` refines each peak from this
#: grid by a bounded search; :func:`elevation_cell` takes the largest sampled
#: value (the module's own CSV table, ``wave_loads.lookup``, also uses 360).
N_PHASE = 360
PILE_PHASES = 144
#: Stream-function order (the module default).
ORDER = 18
#: Member diameter of the ``member`` and ``elevation`` tables (m).
DIAMETER = 1.0

#: Coefficient pairs (Cd, Cm) reported in every member and elevation cell.
#: ``smooth`` and ``rough`` are the module's API RP 2A-WSD / ISO 19902 storm
#: values (register ``api2a.cd.*``, ``api2a.cm.*``; see the README).
COMBOS = {"drag": (1.0, 0.0), "inertia": (0.0, 1.0), "smooth": (0.65, 1.6), "rough": (1.05, 1.2)}

#: Uniform in-line current speeds (m/s) with one ``member`` table each. The
#: module's current profiles are unidirectional (speed >= 0), so an opposing
#: current is outside its support.
CURRENTS = (0.0, 0.5, 1.0, 1.5, 2.0)
ELEVATION_CURRENTS = (0.0, 1.0)

#: Sea states of the ``coeff`` tables: (height m, period s, depth m, current m/s, stretching).
#: ``reference`` is the module's reference case (``wave_loads.codes.REFERENCE_CASE``).
#: ``airy_none`` is linear with no stretching, so closed forms check it.
COEFF_CASES = {
    "reference": (18.6, 12.6, 100.0, 1.0, "wheeler"),
    "shallow": (6.0, 8.0, 15.0, 0.5, "wheeler"),
    "airy_none": (2.0, 16.0, 300.0, 0.0, "none"),
}


def _probe(x: float) -> list:
    """An edge value and the value one part in 1e9 below it."""
    return [x * (1.0 - 1e-9), x]


AXES = {
    # member and elevation tables (most non-linear first: see the README)
    "height_m": [1.0, 2.0, 4.0, 6.0, 8.0, 10.0, 12.0, 15.0, 20.0, 25.0, 30.0],
    "period_s": [4.0, 5.0, 6.0, 8.0, 10.0, 12.0, 14.0, 16.0, 18.0, 20.0],
    "depth_m": [10.0, 20.0, 30.0, 50.0, 75.0, 100.0, 150.0, 200.0, 300.0],
    # elevation table
    "z_over_d": [-1.0, -0.8, -0.6, -0.4, -0.2, -0.1, -0.05, 0.0],
    "e_height_m": [1.0, 2.0, 5.0, 10.0, 15.0, 20.0, 25.0],
    "e_period_s": [5.0, 8.0, 10.0, 12.0, 15.0, 18.0],
    "e_depth_m": [20.0, 50.0, 100.0, 200.0],
    # coeff tables
    "diameter_m": [0.1, 0.25, 0.5, 1.0, 2.0, 4.0, 6.0, 8.0],
    "cd": [0.0, 0.5, 0.65, 0.8, 1.05, 1.2, 1.5, 2.0],
    "cm": [0.0, 1.0, 1.2, 1.6, 2.0, 2.5],
    # pile table
    "p_height_m": [1.0, 2.0, 4.0, 6.0, 8.0, 10.0, 15.0, 20.0],
    "p_period_s": [4.0, 6.0, 8.0, 10.0, 12.0, 14.0, 16.0, 20.0],
    "p_depth_m": [10.0, 20.0, 50.0, 100.0, 200.0],
    "p_diameter_m": [0.5, 1.0, 2.0, 4.0, 6.0],
    # instant table (Deckhand tool function)
    "i_diameter_m": [0.05, 0.1, 0.2, 0.4239, 0.6, 1.0, 1.5, 2.0, 3.0],
    "velocity_m_s": [-4.0, -2.0, -1.0, -0.5, -0.1, 0.0, 0.1, 0.5, 1.0, 2.0, 4.0],
    "acceleration_m_s2": [-5.0, -1.0, -0.1, 0.0, 0.1, 0.5, 1.0, 5.0],
    "i_cd": [0.0, 0.7, 1.2, 2.0],
    "i_cm": [0.0, 1.0, 2.0, 3.29],
    "cl": [0.0, 0.9, 1.5],
}

_GRID_KEYS = {
    "member": ("height_m", "period_s", "depth_m"),
    "elevation": ("z_over_d", "e_height_m", "e_period_s", "e_depth_m"),
    "coeff": ("diameter_m", "cd", "cm"),
    "pile": ("p_height_m", "p_period_s", "p_depth_m", "p_diameter_m"),
    "instant": ("i_diameter_m", "velocity_m_s", "acceleration_m_s2", "i_cd", "i_cm", "cl"),
}
_RENAME = {"e_height_m": "height_m", "e_period_s": "period_s", "e_depth_m": "depth_m",
           "p_height_m": "height_m", "p_period_s": "period_s", "p_depth_m": "depth_m",
           "p_diameter_m": "diameter_m", "i_diameter_m": "diameter_m", "i_cd": "cd", "i_cm": "cm"}

MAX_CELLS = {"member": 4_000, "elevation": 8_000, "coeff": 2_500, "pile": 8_000, "instant": 60_000}


def _f(x, name: str = "input") -> float:
    """Plain float of an axis or fixed value.

    Accepts ``int``, ``float`` and NumPy integer and floating scalars. Refuses
    ``bool`` and ``numpy.bool_`` (not read as 0 or 1, as the module functions
    refuse them since issue 6378), ``None``, text and any other NumPy scalar,
    such as ``numpy.timedelta64`` (a ``numpy.signedinteger`` subclass whose
    ``float()`` is its raw count), with ``ValueError``. NaN and infinity pass
    through here; the module function refuses them.
    """
    if isinstance(x, (bool, np.bool_)) or not isinstance(x, numbers.Real):
        raise ValueError(f"{name} must be a real number, not {type(x).__name__} {x!r}")
    if isinstance(x, np.generic) and x.dtype.kind not in "iuf":
        raise ValueError(f"{name} must be a real number, not {type(x).__name__} {x!r}")
    value = validate.real(name, x)
    if value == 0.0 and x != 0:
        raise ValueError(f"{name} is nonzero but underflows to zero as a float")
    return value


_POSITIVE = {"height_m", "period_s", "depth_m", "diameter_m"}
_NON_NEGATIVE = {"cd", "cm", "cl"}


def _checked(name: str, raw) -> float:
    """A finite real input; positive H, T, d and D; non-negative Cd, Cm and Cl; z/d in [-1, 0]."""
    v = _f(raw, name)
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite, got {raw!r}")
    if name in _POSITIVE and v <= 0:
        raise ValueError(f"{name} must be positive, got {raw!r}")
    if name in _NON_NEGATIVE and v < 0:
        raise ValueError(f"{name} must be non-negative, got {raw!r}")
    if name == "z_over_d" and not -1.0 <= raw <= 0.0:
        raise ValueError(f"z_over_d must be in [-1, 0] (seabed to still water), got {raw!r}")
    return v


def _tag(c: float) -> str:
    return f"{c:g}".replace(".", "p")


def table_names() -> list:
    """Every table this module builds, in build order."""
    return ([f"member_u{_tag(c)}" for c in CURRENTS] + [f"coeff_{k}" for k in COEFF_CASES]
            + [f"elevation_u{_tag(c)}" for c in ELEVATION_CURRENTS] + ["pile", "instant"])


def _kind(name: str) -> str:
    if not isinstance(name, str) or name not in table_names():
        raise ValueError(f"name must be one of {table_names()}, got {name!r}")
    return name.split("_")[0]


# ---------------------------------------------------------------------------
# Wave state (module chain), cached per input
# ---------------------------------------------------------------------------
_WAVES: dict = {}


def wave_state(height_m: float, period_s: float, depth_m: float, current_m_s: float = 0.0,
               stretching: str = "wheeler") -> dict:
    """The wave a cell uses, by the module's chain (``wave_loads.codes.evaluate``).

    Slab (uniform) current profile; apparent period by the Doppler shift; the
    chart entered with the apparent period; the wave of that period. Returns a
    dict with ``wave`` (None for a breaking or non-converged wave), the chart
    values and the kwargs for ``morison_member_load``.
    """
    h, t, d = _f(height_m, "height_m"), _f(period_s, "period_s"), _f(depth_m, "depth_m")
    c = _f(current_m_s, "current_m_s")
    if not isinstance(stretching, str) or stretching not in ("wheeler", "none"):
        raise ValueError("stretching must be 'wheeler' or 'none'")
    key = (h, t, d, c, stretching)
    if key in _WAVES:
        return _WAVES[key]
    profile = PROFILE_RULES["slab"](c, d)
    # A slab has exactly V_i = c. Profile quadrature misses the surface in deep water.
    t_app, _, vi = apparent_period(t, d, c)
    ch = select_theory(h, t_app, d)
    state = {"wave": None, "region": ch.region, "method": ch.method, "t_app": t_app, "v_i": vi,
             "h_over_hb": ch.relative_height, "ursell": ch.ursell, "converged": True, "order_warning": False,
             "load_kw": {"current": profile, "accel_scale": t_app / t}}
    validate.finite("H/Hb", ch.relative_height)
    validate.finite("Ursell number", ch.ursell)
    if stretching == "none" and ch.region != "breaking":
        state["method"] = "airy"
    state["solver_error"] = ""
    if state["method"] != "none":
        try:
            with warnings.catch_warnings():
                # Recorded as the flag ``order_warning`` (issue 6382), not printed per cell.
                warnings.simplefilter("ignore", StreamFunctionOrderWarning)
                state["wave"] = make_wave(state["method"], h, t_app, d, ORDER, stretching)
        except (RuntimeError, np.linalg.LinAlgError) as exc:
            # The module documents RuntimeError for a stream function that does
            # not converge (a singular Jacobian included since issue 6377); any
            # other type escaping is an invariant break.
            state["converged"] = False
            state["solver_error"] = type(exc).__name__
        else:
            state["order_warning"] = not getattr(state["wave"], "tail_ratio", 0.0) <= ORDER_TAIL_LIMIT
    _WAVES[key] = state
    return state


def _depth_order(wave) -> int:
    # Drag decays as exp(2kz). Gauss node spacing near the surface scales
    # as d/n², so keep kd/n² <= 1/16 even for short waves in deep water.
    kd = wave.k * wave.depth
    if not 0 < kd <= 1024**2 / 16:
        raise ValueError("wave period and depth exceed the 1024-point integration limit")
    return max(64, math.ceil(4 * math.sqrt(kd)))


def _peaks(state: dict, diameter: float, cd: float, cm: float) -> tuple[float, float]:
    ld = morison_member_load(state["wave"], diameter, cd, cm, n_phase=N_PHASE,
                             n_z=_depth_order(state["wave"]), **state["load_kw"])
    return validate.finite("base shear", ld.base_shear), validate.finite("moment", ld.overturning_moment)


def _flags(state: dict) -> dict:
    return {"breaking": state["region"] == "breaking", "stream_function": state["method"] == "stream_function",
            "no_convergence": not state["converged"], "solver_error": state["solver_error"],
            "order_warning": state["order_warning"]}


# ---------------------------------------------------------------------------
# Cells
# ---------------------------------------------------------------------------
def member_cell(height_m: float, period_s: float, depth_m: float, *, current_m_s: float = 0.0) -> dict:
    """Peak base shear (kN) and seabed moment (kN m) on a 1 m member, per coefficient pair.

    Breaking (H >= H_b at the apparent period) or non-converged cells keep
    their chart values and hold NaN loads.
    """
    st = wave_state(height_m, period_s, depth_m, current_m_s)
    out = {"t_app_s": st["t_app"], "h_over_hb": st["h_over_hb"], "ursell": st["ursell"], **_flags(st)}
    for k, (cd, cm) in COMBOS.items():
        if st["wave"] is None:
            out[f"{k}_shear_kn"] = out[f"{k}_otm_knm"] = math.nan
            continue
        f, m = _peaks(st, DIAMETER, cd, cm)
        out[f"{k}_shear_kn"], out[f"{k}_otm_knm"] = f / 1e3, m / 1e3
    rs = out["rough_shear_kn"]
    out["log10_rough_shear"] = math.log10(rs) if rs > 0 else math.nan
    out["wavelength_m"] = st["wave"].wavelength if st["wave"] is not None else math.nan
    return out


def coeff_cell(diameter_m: float, cd: float, cm: float, *, case: str = "reference") -> dict:
    """Peak loads for one (D, Cd, Cm) in the fixed sea state ``case``.

    ``drag_*`` is the drag term alone (Cd, Cm 0), ``inertia_*`` the inertia
    term alone (Cd 0, Cm), ``total_*`` both. ``combination`` is the total
    shear over the larger single-term shear (1 when one term is zero).
    """
    if not isinstance(case, str) or case not in COEFF_CASES:
        raise ValueError(f"case must be one of {list(COEFF_CASES)}")
    h, t, d, c, stretch = COEFF_CASES[case]
    st = wave_state(h, t, d, c, stretch)
    D, cd, cm = _f(diameter_m, "diameter_m"), _f(cd, "cd"), _f(cm, "cm")
    out = {}
    for k, (a, b) in (("total", (cd, cm)), ("drag", (cd, 0.0)), ("inertia", (0.0, cm))):
        f, m = _peaks(st, D, a, b)
        out[f"{k}_shear_kn"], out[f"{k}_otm_knm"] = f / 1e3, m / 1e3
    big = max(out["drag_shear_kn"], out["inertia_shear_kn"])
    out["combination"] = out["total_shear_kn"] / big if big > 0 else 1.0
    out["d_over_l"] = D / st["wave"].wavelength
    out["diffraction"] = out["d_over_l"] > 0.2  # the module assumes D/L small
    return out


def elevation_cell(z_over_d: float, height_m: float, period_s: float, depth_m: float, *,
                   current_m_s: float = 0.0) -> dict:
    """Peak force per metre (N/m) at elevation ``z = z_over_d * depth`` over the cycle.

    ``line_load`` at :data:`N_PHASE` phases; phases where the point is above
    the instantaneous surface are skipped (dry). ``wet_fraction`` is the share
    of wet phases.

    ``z_over_d`` must be finite, not a boolean, and in [-1, 0] (seabed to
    still water level); anything else raises ``ValueError``, as in
    :func:`lookup_load`.
    """
    zd = _checked("z_over_d", z_over_d)
    st = wave_state(height_m, period_s, depth_m, current_m_s)
    out = {"h_over_hb": st["h_over_hb"], **_flags(st)}
    cols = [f"{k}_n_per_m" for k in COMBOS]
    if st["wave"] is None:
        out.update({c: math.nan for c in cols})
        out["log10_rough"] = out["wet_fraction"] = math.nan
        return out
    wave, d = st["wave"], _f(depth_m)
    z = np.array([zd * d])
    cur = _current_lookup(st["load_kw"]["current"], d)
    r = st["load_kw"]["accel_scale"]
    best = dict.fromkeys(COMBOS, 0.0)
    wet = 0
    for theta in np.linspace(0.0, 2.0 * math.pi, N_PHASE, endpoint=False):
        if wave.top(float(theta)) < z[0]:
            continue
        wet += 1
        for k, (cd, cm) in COMBOS.items():
            f = abs(float(line_load(wave, float(theta), z, DIAMETER, cd, cm, cur, 1.0, 1.0, r, RHO_SEAWATER)[0]))
            best[k] = max(best[k], f)
    for k in COMBOS:
        out[f"{k}_n_per_m"] = best[k]
    out["log10_rough"] = math.log10(best["rough"]) if best["rough"] > 0 else math.nan
    out["wet_fraction"] = wet / N_PHASE
    return out


def pile_cell(height_m: float, period_s: float, depth_m: float, diameter_m: float, *,
              cd: float = 1.0, cm: float = 2.0) -> dict:
    """``wind_energy.waves.morison_pile_load`` (total, drag only, inertia only) and ``wave_loads`` Airy.

    ``member_*`` is ``morison_member_load`` on the same Airy wave (Wheeler,
    no current), as the reference for the pile function.

    ``shear_phase_deg`` locates peak shear and ``phase_deg`` locates peak moment.
    ``morison_pile_load`` refuses H >= 2d (issue 6376); such a cell holds NaN
    loads and the flag ``pile_refused``. Such a wave is past the depth limit
    of breaking (H_b <= 0.78 d). Any other refusal is raised.
    """
    h, t, d = _f(height_m, "height_m"), _f(period_s, "period_s"), _f(depth_m, "depth_m")
    # D, Cd and Cm are checked first, so a bad one is raised and not hidden by
    # the H >= 2d branch below.
    D = _checked("diameter_m", diameter_m)
    cd, cm = _checked("cd", cd), _checked("cm", cm)
    ch = select_theory(h, t, d)
    try:
        tot = morison_pile_load(h, t, d, D, cd, cm, n_phase=PILE_PHASES)
    except ValueError:
        if not h >= 2.0 * d:
            raise
        keys = ("shear_kn", "moment_knm", "drag_shear_kn", "drag_moment_knm", "inertia_shear_kn",
                "inertia_moment_knm", "inertia_amplitude_kn", "phase_deg", "shear_phase_deg",
                "member_shear_kn",
                "member_moment_knm", "log10_shear")
        return {**{k: math.nan for k in keys}, "ursell": math.nan, "h_over_hb": ch.relative_height,
                "beyond_linear": ch.region != "linear", "pile_refused": True}
    dr = morison_pile_load(h, t, d, D, cd, 0.0, n_phase=PILE_PHASES)
    ine = morison_pile_load(h, t, d, D, 0.0, cm, n_phase=PILE_PHASES)
    wave = make_wave("airy", h, t, d)
    m = morison_member_load(wave, D, cd, cm, n_phase=N_PHASE, n_z=_depth_order(wave))
    loads = {
        "shear_kn": tot["base_shear_kn"], "moment_knm": tot["mudline_moment_knm"],
        "drag_shear_kn": dr["base_shear_kn"], "drag_moment_knm": dr["mudline_moment_knm"],
        "inertia_shear_kn": ine["base_shear_kn"], "inertia_moment_knm": ine["mudline_moment_knm"],
        "inertia_amplitude_kn": tot["inertia_amplitude_kn"], "phase_deg": tot["phase_deg"],
        "shear_phase_deg": tot["shear_phase_deg"],
        "member_shear_kn": m.base_shear / 1e3, "member_moment_knm": m.overturning_moment / 1e3,
    }
    for key, value in loads.items():
        validate.finite(key, value)
    return {
        **loads,
        "log10_shear": math.log10(loads["shear_kn"]) if loads["shear_kn"] > 0 else math.nan,
        "ursell": tot["ursell_number"], "h_over_hb": ch.relative_height,
        "beyond_linear": ch.region != "linear", "pile_refused": False,
    }


def instant_cell(diameter_m: float, velocity_m_s: float, acceleration_m_s2: float, cd: float, cm: float,
                 cl: float, *, rho: float = 1025.0) -> dict:
    """``hydrodynamic_loads`` (the Deckhand tool function), N/m."""
    r = hydrodynamic_loads(_f(diameter_m, "diameter_m"), _f(velocity_m_s, "velocity_m_s"),
                           _f(acceleration_m_s2, "acceleration_m_s2"), _f(rho, "rho"), _f(cd, "cd"),
                           _f(cm, "cm"), _f(cl, "cl"))
    return {"drag_n_per_m": validate.finite("drag", r.drag_n_per_m),
            "inertia_n_per_m": validate.finite("inertia", r.inertia_n_per_m),
            "total_n_per_m": validate.finite("total", r.total_horizontal_n_per_m),
            "lift_n_per_m": validate.finite("lift", r.lift_n_per_m)}


# ---------------------------------------------------------------------------
# Building
# ---------------------------------------------------------------------------
def _grid(kind: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    if overrides is not None and not isinstance(overrides, Mapping):
        raise ValueError("grid must map axis names to values")
    over = dict(overrides or {})
    out = {}
    for key in _GRID_KEYS[kind]:
        axis = _RENAME.get(key, key)
        # sweep converts coordinates to float before calling the cell.
        nodes = over.pop(axis, AXES[key])
        if isinstance(nodes, (str, bytes, bytearray, memoryview, Mapping)):
            raise ValueError(f"{axis} must be a sequence of numeric nodes")
        try:
            values = iter(nodes)
        except TypeError as exc:
            raise ValueError(f"{axis} must be a sequence of numeric nodes") from exc
        out[axis] = [_checked(axis, v) for v in values]
    if over:
        raise ValueError(f"unknown {kind} grid axes: {list(over)}")
    return out


def _current_of(name: str) -> float:
    return float(name.split("_u", 1)[1].replace("p", "."))


def build_table(name: str, grid: Optional[Mapping[str, Sequence[float]]] = None, *, refine: bool = True,
                max_cells: Optional[int] = None) -> Table:
    """Sweep one of :func:`table_names`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where a flag flips (breaking, chart theory,
    D/L > 0.2, beyond the linear region) or an output bends more than its
    tolerance: log10 of the rough-pair shear by 0.04 (``member``), the
    combination factor by 0.01 (``coeff``), log10 of the rough-pair local
    force by 0.04 (``elevation``), log10 shear by 0.04 (``pile``) and
    drag by 50 N/m (``instant``).
    """
    kind = _kind(name)
    if max_cells is None:
        max_cells = MAX_CELLS[kind]
    if isinstance(max_cells, (bool, np.timedelta64)) or not isinstance(max_cells, (int, np.integer)) or max_cells < 1:
        raise ValueError("max_cells must be a positive integer")
    if not isinstance(refine, (bool, np.bool_)):
        raise ValueError("refine must be a boolean")
    g = _grid(kind, grid)
    fixed: dict = {}
    scale: dict = {}
    if kind == "member":
        func, fixed = member_cell, {"current_m_s": _current_of(name)}
        flags, tol = ("breaking", "stream_function", "no_convergence"), {"log10_rough_shear": 0.04}
        fn = "wave_loads.loads.morison_member_load (chart theory, Doppler, slab current)"
    elif kind == "coeff":
        func, fixed = coeff_cell, {"case": name.split("_", 1)[1]}
        flags, tol = ("diffraction",), {"combination": 0.01}
        scale = {"diameter_m": "log"}
        fn = "wave_loads.loads.morison_member_load"
    elif kind == "elevation":
        func, fixed = elevation_cell, {"current_m_s": _current_of(name)}
        flags, tol = ("breaking", "stream_function", "no_convergence"), {"log10_rough": 0.04}
        fn = "wave_loads.loads.line_load (chart theory, Doppler, slab current)"
    elif kind == "pile":
        func, flags, tol = pile_cell, ("beyond_linear", "pile_refused"), {"log10_shear": 0.04}
        scale = {"diameter_m": "log"}
        fn = "wind_energy.waves.morison_pile_load; wave_loads.loads.morison_member_load (Airy)"
    else:
        func, flags, tol = instant_cell, (), {"drag_n_per_m": 50.0}
        fn = "subsea.on_bottom_stability.simplified.hydrodynamic_loads"
    table = sweep(func, g, fixed, flags=flags, refine_tol=tol, refine=refine, axis_scale=scale,
                  max_cells=max_cells)
    table.meta.update({"table": name, "function": "digitalmodel." + fn})
    if kind == "pile":
        table.meta.update(n_phase=PILE_PHASES, member_n_phase=N_PHASE)
    elif kind != "instant":
        table.meta["n_phase"] = N_PHASE
    if kind in ("member", "elevation"):
        table.meta.update({"diameter_m": DIAMETER, "combos_cd_cm": COMBOS, "current_profile": "slab"})
    if kind == "coeff":
        h, t, d, c, s = COEFF_CASES[fixed["case"]]
        table.meta.update({"height_m": h, "period_s": t, "depth_m": d, "current_m_s": c, "stretching": s})
    return table


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
class Scaling(Invariant):
    """``output`` scales as ``along ** power`` between neighbours on every grid line.

    For each neighbouring pair (i, j) along ``along`` with both values finite
    and non-zero, out_j / out_i == (x_j / x_i) ** power within ``rel_tol``.
    """

    def __init__(self, output: str, along: str, power: float, *, rel_tol: float = 1e-9,
                 name: Optional[str] = None) -> None:
        self.output, self.along = output, along
        self.power = _checked("power", power)
        self.rel_tol = validate.non_negative("rel_tol", _f(rel_tol, "rel_tol"))
        self.name = name or f"{output} proportional to {along}^{power:g}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                a, b = _num(table[i][self.output]), _num(table[j][self.output])
                xa, xb = _num(table[i][self.along]), _num(table[j][self.along])
                if not all(math.isfinite(t) for t in (a, b, xa, xb)) or 0.0 in (a, b, xa, xb):
                    continue
                n += 1
                want = (xb / xa) ** self.power
                got = b / a
                if abs(got / want - 1.0) > self.rel_tol:
                    out.append(Violation(self.name, [table.inputs_of(table[i]), table.inputs_of(table[j])],
                                         f"{self.output} ratio {got:.15g}, expected {want:.15g}", [a, b]))
        return out, n


def _at_least(total: str, term: str, factor: float = 1.0, rel: float = 1e-9):
    """Row rule: ``total >= factor * term`` (NaN cells pass; NoNaN covers them)."""
    factor = _checked("factor", factor)
    rel = validate.non_negative("rel", _f(rel, "rel"))

    def ok(r) -> bool:
        a, b = _num(r[total]), factor * _num(r[term])
        if math.isnan(a) or math.isnan(b):
            return True
        return a >= b * (1.0 - rel)
    fac = "" if factor == 1.0 else f"{factor:g} x "
    return RowRule(f"{total} >= {fac}{term}", ok, lambda r: f"{r[total]!r} vs {fac}{r[term]!r}")


def _is_true(x) -> bool:
    """A flag read from a built table or a CSV (``True`` or the text ``"True"``)."""
    return str(x) == "True"


def _rel_equal(a: float, b: float, rel: float) -> bool:
    return math.isfinite(a) and math.isfinite(b) and abs(a - b) <= rel * max(abs(a), abs(b), 1e-300)


_SOLVER_RULE = RowRule("a stream function that fails raises RuntimeError (documented)",
                       lambda r: (r.get("solver_error") or "") in ("", "RuntimeError"),
                       lambda r: f"raised {r.get('solver_error')!r}, H/Hb {r.get('h_over_hb')!r}")


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    kind = _kind(name)
    if kind == "member":
        cols = [f"{k}_{q}" for k in COMBOS for q in ("shear_kn", "otm_knm")]
        out = [_SOLVER_RULE, RowRule("loads finite unless breaking or not converged",
                       lambda r: r["breaking"] or r["no_convergence"]
                       or all(math.isfinite(_num(r[c])) for c in cols),
                       lambda r: f"{[r[c] for c in cols]}")]
        out += [Monotone(c, "height_m", "non_decreasing", rel_tol=1e-7, name=f"{c} non-decreasing in H")
                for c in cols]
        for k in ("smooth", "rough"):
            cd, cm = COMBOS[k]
            for q in ("shear_kn", "otm_knm"):
                out.append(_at_least(f"{k}_{q}", f"drag_{q}", cd, 1e-7))
                out.append(_at_least(f"{k}_{q}", f"inertia_{q}", cm, 1e-7))
        return out
    if kind == "coeff":
        out = [NoNaN()]
        for q in ("shear_kn", "otm_knm"):
            out += [
                Scaling(f"drag_{q}", "diameter_m", 1.0, name=f"drag {q} proportional to D"),
                Scaling(f"inertia_{q}", "diameter_m", 2.0, name=f"inertia {q} proportional to D^2"),
                Scaling(f"drag_{q}", "cd", 1.0, name=f"drag {q} proportional to Cd"),
                Scaling(f"inertia_{q}", "cm", 1.0, name=f"inertia {q} proportional to Cm"),
                _at_least(f"total_{q}", f"drag_{q}", 1.0, 1e-7),
                _at_least(f"total_{q}", f"inertia_{q}", 1.0, 1e-7),
                Monotone(f"total_{q}", "diameter_m", "non_decreasing", rel_tol=1e-7),
                Monotone(f"total_{q}", "cd", "non_decreasing", rel_tol=1e-7),
                Monotone(f"total_{q}", "cm", "non_decreasing", rel_tol=1e-7),
            ]
        return out
    if kind == "elevation":
        cols = [f"{k}_n_per_m" for k in COMBOS]
        # Peaks are the largest of 360 sampled phases: allow the sampling error (1 - cos 0.5 deg).
        rel = 1e-4
        out = [_SOLVER_RULE, RowRule("loads finite unless breaking or not converged",
                       lambda r: r["breaking"] or r["no_convergence"]
                       or all(math.isfinite(_num(r[c])) for c in cols),
                       lambda r: f"{[r[c] for c in cols]}")]
        # abs_tol: deep-water stream-function drag at the seabed is round-off (about 1e-25 N/m).
        out += [Monotone(c, "height_m", "non_decreasing", rel_tol=rel, abs_tol=1e-6,
                         name=f"{c} non-decreasing in H") for c in cols]
        for k in ("smooth", "rough"):
            cd, cm = COMBOS[k]
            out.append(_at_least(f"{k}_n_per_m", "drag_n_per_m", cd, rel))
            out.append(_at_least(f"{k}_n_per_m", "inertia_n_per_m", cm, rel))
        return out
    if kind == "pile":
        loads = ("shear_kn", "moment_knm", "drag_shear_kn", "drag_moment_knm", "inertia_shear_kn",
                 "inertia_moment_knm", "member_shear_kn", "member_moment_knm")
        return [
            RowRule("pile loads finite unless refused (H >= 2d)",
                    lambda r: _is_true(r.get("pile_refused")) or all(math.isfinite(_num(r[c])) for c in loads),
                    lambda r: f"{[r[c] for c in loads]}"),
            RowRule("pile refused only at H >= 2d",
                    lambda r: _is_true(r.get("pile_refused")) == (_num(r["height_m"]) >= 2.0 * _num(r["depth_m"])),
                    lambda r: f"refused {r.get('pile_refused')!r} at H {r['height_m']!r}, d {r['depth_m']!r}"),
            Scaling("drag_shear_kn", "diameter_m", 1.0, name="drag shear proportional to D"),
            Scaling("drag_moment_knm", "diameter_m", 1.0, name="drag moment proportional to D"),
            Scaling("inertia_shear_kn", "diameter_m", 2.0, name="inertia shear proportional to D^2"),
            Scaling("inertia_moment_knm", "diameter_m", 2.0, name="inertia moment proportional to D^2"),
            *[Monotone(c, "height_m", "non_decreasing", name=f"{c} non-decreasing in H")
              for c in ("shear_kn", "moment_knm", "drag_shear_kn", "inertia_shear_kn")],
            _at_least("shear_kn", "drag_shear_kn"),
            _at_least("shear_kn", "inertia_shear_kn"),
            _at_least("moment_knm", "drag_moment_knm"),
            _at_least("moment_knm", "inertia_moment_knm"),
            RowRule("pile moment = wave_loads Airy moment within 0.5 %",
                    lambda r: _is_true(r.get("pile_refused"))
                    or _rel_equal(r["moment_knm"], r["member_moment_knm"], 5e-3),
                    lambda r: f"{r['moment_knm']!r} vs {r['member_moment_knm']!r}"),
            RowRule("pile shear = wave_loads Airy shear within 0.5 %",
                    lambda r: _is_true(r.get("pile_refused"))
                    or _rel_equal(r["shear_kn"], r["member_shear_kn"], 5e-3),
                    lambda r: f"{r['shear_kn']!r} vs {r['member_shear_kn']!r}"),
        ]
    if kind == "instant":
        rho = 1025.0
        return [
            NoNaN(),
            Scaling("drag_n_per_m", "diameter_m", 1.0, name="drag proportional to D"),
            Scaling("inertia_n_per_m", "diameter_m", 2.0, name="inertia proportional to D^2"),
            Scaling("lift_n_per_m", "diameter_m", 1.0, name="lift proportional to D"),
            Scaling("drag_n_per_m", "cd", 1.0, name="drag proportional to Cd"),
            Scaling("inertia_n_per_m", "cm", 1.0, name="inertia proportional to Cm"),
            Scaling("lift_n_per_m", "cl", 1.0, name="lift proportional to Cl"),
            Scaling("inertia_n_per_m", "acceleration_m_s2", 1.0, name="inertia proportional to a"),
            RowRule("drag = (rho/2) Cd D |U| U",
                    lambda r: _rel_equal(r["drag_n_per_m"],
                                         0.5 * rho * r["cd"] * r["diameter_m"] * abs(r["velocity_m_s"])
                                         * r["velocity_m_s"], 1e-14),
                    lambda r: f"{r['drag_n_per_m']!r}"),
            RowRule("drag has the sign of U", lambda r: r["drag_n_per_m"] * r["velocity_m_s"] >= 0.0,
                    lambda r: f"{r['drag_n_per_m']!r} at U {r['velocity_m_s']!r}"),
            RowRule("lift >= 0", lambda r: r["lift_n_per_m"] >= 0.0, lambda r: f"{r['lift_n_per_m']!r}"),
            RowRule("total = drag + inertia",
                    lambda r: r["total_n_per_m"] == r["drag_n_per_m"] + r["inertia_n_per_m"],
                    lambda r: f"{r['total_n_per_m']!r}"),
        ]
    raise ValueError(f"no invariants for {name!r}")


# ---------------------------------------------------------------------------
# Input probes
# ---------------------------------------------------------------------------
#: Unusual inputs given to each function (function, input, value). Each probe
#: that the function accepts is listed in :data:`KNOWN_CAUSES`.
PROBES = (
    ("member", "diameter", math.nan), ("member", "diameter", 0.0), ("member", "cd", -1.0),
    ("member", "diameter", True),
    ("pile", "height_m", math.nan), ("pile", "height_m", 0.0), ("pile", "diameter_m", math.nan),
    ("pile", "diameter_m", 0.0), ("pile", "cd", math.nan), ("pile", "cd", -1.0), ("pile", "cm", -1.0),
    ("pile", "period_s", 0.0), ("pile", "depth_m", 0.0), ("pile", "height_m", True), ("pile", "height_m", 100.0),
    ("instant", "od_total_m", math.nan), ("instant", "od_total_m", 0.0), ("instant", "cd", -1.0),
    ("instant", "water_velocity_m_s", math.nan), ("instant", "water_velocity_m_s", True),
)

#: Issue that records why a probe is accepted (or refused other than by
#: ValueError), keyed by (function, input). Empty: since the fixes of issues
#: 6376 (``morison_pile_load`` input checks) and 6378 (booleans refused), every
#: probe raises ``ValueError``.
KNOWN_CAUSES: dict = {}

#: The order-18 stream function can lose convergence near breaking (#6382).
#: The module warns and the table records order_warning. Peak shear (#6539)
#: and depth quadrature (#6612) are fixed, so no pile break is expected.
KNOWN_BREAKS = {"inertia_shear_kn non-decreasing in H": 6382}


_PROBE_BASE = {
    "member": {"diameter": 1.0, "cd": 1.0, "cm": 1.6},
    "pile": {"height_m": 5.0, "period_s": 10.0, "depth_m": 50.0, "diameter_m": 1.0, "cd": 1.0, "cm": 2.0},
    "instant": {"od_total_m": 0.4239, "water_velocity_m_s": 1.0, "water_acceleration_m_s2": 0.5,
                "rho_seawater": 1025.0, "cd": 0.7, "cm": 3.29, "cl": 0.9},
}


def range_probes() -> list:
    """Call each function with each of :data:`PROBES`; record refusals.

    A refusal is any exception (a ``ZeroDivisionError`` is recorded by type).
    """
    out = []
    for func, name, value in PROBES:
        kw = dict(_PROBE_BASE[func])
        kw[name] = value
        try:
            if func == "member":
                res = morison_member_load(make_wave("airy", 5.0, 10.0, 50.0), n_phase=72, **kw).base_shear
            elif func == "pile":
                res = morison_pile_load(**kw)["base_shear_kn"]
            else:
                res = hydrodynamic_loads(**kw).drag_n_per_m
        except Exception as exc:  # noqa: BLE001 - every refusal is recorded by type
            out.append({"function": func, "input": name, "value": repr(value), "refused": True,
                        "error": type(exc).__name__, "result": None})
            continue
        out.append({"function": func, "input": name, "value": repr(value), "refused": False,
                    "error": None, "result": res})
    return out


# ---------------------------------------------------------------------------
# Lookup
# ---------------------------------------------------------------------------
def lookup_load(table: Table, outputs: Optional[Sequence[str]] = None, **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that refuses a bad input instead of guessing.

    Accepted input domain, each refused with ``ValueError``:

    * every swept input is a finite real number (``int``, ``float``, NumPy
      integer or floating scalar); ``bool``, ``numpy.bool_``, ``None`` and
      text are refused;
    * height, period, depth and diameter > 0; Cd, Cm and Cl >= 0; ``z_over_d``
      in [-1, 0]; velocity and acceleration of the ``instant`` table take any sign;
    * any other key must be a fixed input of the table at its fixed value
      (for example ``current_m_s`` of a ``member_u<c>`` table); a fixed input
      whose fixed value is a number must itself be a finite real number, as
      for a swept input (so ``numpy.timedelta64``, ``Decimal`` and complex
      values are refused even when their raw count equals it); a key the
      table neither sweeps nor fixes, or a fixed input at another value, is
      refused by :func:`~digitalmodel.lookup.lookup`, since the table does not
      cover it.

    A missing swept input raises ``KeyError``, and so does an output name the
    table does not hold. A stream-function order warning makes the load
    untrusted even when every contributing node has the same warning.
    """
    clean = {}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = _checked(a, point[a])
    for k, v in point.items():
        if k in clean:
            continue
        if isinstance(v, (bool, np.bool_)):
            raise ValueError(f"{k} must not be a boolean, got {v!r}")
        fixed = table.fixed.get(k)
        if isinstance(fixed, numbers.Real) and not isinstance(fixed, (bool, np.bool_)):
            # lookup() compares float(v) == float(fixed), which reads a timedelta64 as its raw count.
            validate.finite(k, _f(v, k))
            if v != fixed:
                raise ValueError(f"{k} must equal the fixed value {fixed!r}")
        elif isinstance(fixed, str) and not isinstance(v, str):
            raise ValueError(f"{k} must be a string")
    if outputs is not None:
        unknown = [o for o in outputs if o not in table.outputs]
        if unknown:
            raise KeyError(f"outputs {unknown} are not in the table; it holds {table.outputs}")
    result = lookup(table, {**point, **clean}, outputs)
    if _is_true(result.flags.get("order_warning")):
        result.checks_failed.append("order_warning: check stream-function convergence at higher order")
    # A wider scalar just outside the grid can round onto a boundary node.
    for a, axis in table.axes.items():
        if a not in result.outside_grid and not axis[0] <= point[a] <= axis[-1]:
            result.outside_grid.append(a)
    # A straight line through U|U| or D² can reverse drag plus inertia.
    # Preserve node values, output selection and all grid diagnostics.
    if (table.meta.get("table") == "instant" and result.trusted
            and any(clean[a] not in table.axes[a] for a in ("velocity_m_s", "diameter_m"))):
        exact = instant_cell(**clean)
        result.values = {key: exact[key] for key in result.values}
    return result

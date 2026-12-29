"""Lookup tables: static kick tolerance below a casing shoe (P14 module 26).

Every cell calls :func:`digitalmodel.well.drilling.casing_seats.kick_tolerance`
(the function the Deckhand tool ``casing_kick_tolerance`` ports) on a
:class:`~digitalmodel.well.drilling.casing_seats.CasingSection` built from the
cell inputs. No formula of the module is repeated to produce a tabulated value;
the hand forms below are used only as invariants.

Two tables share one cell function (see ``docs/lookup/kick_tolerance/README.md``):

``kick``
    The lookup table. Axes, in grid order: mud weight ``mw_ppg``, influx
    density ``rho_ppg``, fracture EMW at the shoe ``fg_ppg``, design kick
    intensity over the mud ``ki_ppg``, shoe TVD ``shoe_ft`` and open-hole
    length ``open_ft`` (TD = shoe + open length). Hole 8.5 in and pipe 5 in
    are fixed: the influx height does not depend on them, and the volume at
    another geometry is the height times that annular capacity.
``geometry``
    A coarse grid over all eight inputs, with ``td_ft`` in place of
    ``open_ft`` and hole and pipe diameters as axes, not refined. It checks
    the invariants along TD, shoe depth (at fixed TD), hole and pipe, and
    that the height does not depend on hole or pipe.

A cell the module refuses because the influx would reach the shoe
(:class:`~digitalmodel.well.drilling.casing_seats.InfluxAboveShoeRefused`) is
stored with NaN volume and height and ``refused`` True; the formula height
from the refusal is kept. A cell whose inputs the module rejects (shoe not
above TD, pipe not inside the hole) is stored as NaN with ``invalid`` True;
this happens only in the ``geometry`` table. The minimum acceptable volume
is 0 in every cell, so the module's ``passes`` reads "some tolerance"; compare
``volume_bbl`` with your own minimum.

The volume has two regime boundaries (no tolerance, refused) that cut through
most cells holding a tolerance, so interpolating ``volume_bbl`` is seldom
trusted. Each cell therefore also holds ``available_ft_ppg`` = (KI0 - KI) TD,
from the module's ``zero_volume_kick_intensity_ppg`` (the shoe margin left
after the kick intensity), and ``signed_height_ft`` = that over (MW - rho), the
height before the module clips it at 0 (in a refused cell, the refusal's
formula height). Invariant 13 checks the signed height against the module
height in every cell. ``available_ft_ppg`` is multilinear in the swept inputs,
so :func:`kick_volume` interpolates it to rounding and divides by (MW - rho);
it decides the regime (no tolerance, refused) with the module's own tests on
the point's inputs, so an interpolation residue cannot change the regime.
``margin_filled_psi`` holds a number only in refused cells.

Invariants on every cell (both tables unless stated):

1. a valid, non-refused cell has finite outputs;
2. a stronger shoe (higher ``fg_ppg``) never lowers the volume;
3. heavier mud (higher ``mw_ppg``, at the same kick intensity over the mud,
   as the module defines it) never raises the volume;
4. zero margin (``fg_ppg == mw_ppg``) gives zero volume and "no tolerance";
5. a higher kick intensity never raises the volume;
6. a denser influx never lowers the volume;
7. a longer open hole (deeper TD at the same shoe) never raises the volume;
   (``geometry``) a deeper shoe at the same TD never lowers it;
8. "no tolerance" holds exactly where the volume is 0, and exactly where the
   margin shoe (FG - MW) is within the demand TD KI (KI at least ``ki0_ppg``),
   judged with :func:`~digitalmodel.common.limits.within_limit` (1e-9
   relative) as the module does;
9. volume = height x annular capacity, capacity = (D_h^2 - D_p^2) / 1029.4,
   and a reported height stays below the open-hole length;
10. a refusal happens exactly where the formula height reaches the open hole
    (``within_limit``, as the module);
11. ``ki0_ppg`` = shoe (FG - MW) / TD and the shoe margin = 0.052 shoe (FG - MW);
12. (``geometry``) the height does not change with hole or pipe diameter, the
    volume does not fall with the hole diameter or rise with the pipe diameter;
13. ``signed_height_ft`` equals the module height where there is a tolerance,
    is not above 0 (to the module's 1e-9 relative limit tolerance) where there
    is none, and equals the refusal's formula height, at or within rounding of
    the open hole or above it, where refused.
"""

from __future__ import annotations

import math
from typing import Mapping, Optional, Sequence

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.lookup.invariants import Monotone, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.well.drilling.casing_seats import (
    ANNULAR_CAPACITY_DIVISOR,
    PPG_TO_PSI_PER_FT,
    CasingSection,
    InfluxAboveShoeRefused,
    kick_tolerance,
)

__all__ = [
    "HOLE_IN",
    "PIPE_IN",
    "TABLES",
    "AXES",
    "GEOMETRY_AXES",
    "MAX_CELLS",
    "FLAGS",
    "REFUSED_ONLY_OUTPUTS",
    "kick_cell",
    "geometry_cell",
    "build_table",
    "build_all",
    "invariants",
    "KNOWN_CAUSES",
    "run_probes",
    "lookup_kick",
    "kick_volume",
]

HOLE_IN = 8.5  # reference hole of the ``kick`` table
PIPE_IN = 5.0  # reference pipe OD of the ``kick`` table
TABLES = ("kick", "geometry")
MAX_CELLS = {"kick": 400_000, "geometry": 200_000}
FLAGS = ("no_tolerance", "refused")
REL_TOL = 1e-9  # the repository's limit tolerance (digitalmodel.common.limits)
#: Outputs that hold a number only in refused cells (NaN elsewhere); left out
#: of :func:`lookup_kick`'s default outputs so a NaN there does not untrust it.
REFUSED_ONLY_OUTPUTS = ("margin_filled_psi",)
_BASIS = "lookup table sweep (P14); value is a swept table input, not a design choice"

# Axis order matters: refinement ties are taken in grid order, so the inputs
# the result bends in (mud weight and influx density, through 1/(MW - rho))
# come first. The height is multilinear in fg, ki, shoe and open length.
AXES = {
    "mw_ppg": [9.0, 10.0, 11.0, 12.0, 13.0, 14.0, 15.0, 16.0, 17.0, 18.0, 20.0],
    "rho_ppg": [0.2, 1.0, 2.0, 4.0, 6.0, 8.3],
    "fg_ppg": [9.0, 10.0, 11.0, 12.0, 13.0, 14.0, 15.0, 16.0, 17.0, 18.0, 20.0, 22.0],
    "ki_ppg": [0.0, 0.25, 0.5, 1.0, 2.0, 3.0],
    "shoe_ft": [200.0, 1000.0, 3000.0, 6000.0, 10000.0, 15000.0, 20000.0, 30000.0],
    "open_ft": [50.0, 250.0, 1000.0, 2500.0, 5000.0, 10000.0],
}
GEOMETRY_AXES = {
    "mw_ppg": [9.0, 12.0, 15.0, 18.0],
    "rho_ppg": [0.2, 2.0, 6.0],
    "fg_ppg": [9.0, 12.0, 15.0, 18.0, 22.0],
    "ki_ppg": [0.0, 0.5, 2.0],
    "shoe_ft": [1000.0, 5000.0, 10000.0, 20000.0],
    "td_ft": [2000.0, 6000.0, 12000.0, 25000.0, 40000.0],
    "hole_in": [6.0, 8.5, 12.25, 17.5, 26.0],
    "pipe_in": [2.875, 5.0, 6.625, 9.5],
}
_TABLE_AXES = {"kick": AXES, "geometry": GEOMETRY_AXES}

_NAN_OUT = ("volume_bbl", "influx_height_ft", "shoe_margin_psi", "ki0_ppg",
            "capacity_bbl_ft", "h_over_open")


def _evaluate(mw, rho, fg, ki, shoe, td, hole, pipe) -> dict:
    row = {
        "td_ft": td,
        "open_hole_ft": td - shoe,
        "margin_ppg": fg - mw,
        "influx_gradient_psi_ft": PPG_TO_PSI_PER_FT * rho,
        "formula_height_ft": math.nan,
        "no_tolerance": False,
        "refused": False,
        "invalid": False,
        "status": "",
    }
    section = CasingSection(shoe, td, mw, mw, fg, "fracture_gradient")
    try:
        k = kick_tolerance(
            section,
            influx_density_ppg=rho,
            hole_diameter_in=hole,
            pipe_diameter_in=pipe,
            design_kick_intensity_ppg=ki,
            minimum_volume_bbl=0.0,
            influx_density_basis=_BASIS,
            kick_intensity_basis=_BASIS,
            minimum_volume_basis=_BASIS,
        )
    except InfluxAboveShoeRefused as e:
        row.update({c: math.nan for c in _NAN_OUT})
        row.update({"refused": True, "status": "refused: influx reaches shoe",
                     "formula_height_ft": e.formula_height_ft,
                     "signed_height_ft": e.formula_height_ft,
                     "available_ft_ppg": e.formula_height_ft * (mw - rho),
                     "margin_filled_psi": e.margin_filled_psi})
        return row
    except ValueError as e:
        row.update({c: math.nan for c in _NAN_OUT})
        row.update({"invalid": True, "status": f"invalid: {e}", "signed_height_ft": math.nan,
                    "available_ft_ppg": math.nan})
        return row
    available = (k.zero_volume_kick_intensity_ppg - ki) * td
    row.update({
        # Smooth lookup columns: the shoe margin left after the kick intensity
        # (ft ppg) and the height before the module clips it at 0, both from
        # the module's zero-volume intensity (see the signed-height invariant).
        "available_ft_ppg": available,
        "signed_height_ft": available / (mw - rho),
        "volume_bbl": k.volume_bbl,
        "influx_height_ft": k.influx_height_ft,
        "formula_height_ft": k.influx_height_ft,
        "shoe_margin_psi": k.shoe_margin_psi,
        "ki0_ppg": k.zero_volume_kick_intensity_ppg,
        "capacity_bbl_ft": k.annular_capacity_bbl_ft,
        "h_over_open": k.influx_height_ft / (td - shoe),
        "margin_filled_psi": math.nan,
        "no_tolerance": k.status == "no tolerance",
        "status": k.status,
    })
    return row


def kick_cell(mw_ppg, rho_ppg, fg_ppg, ki_ppg, shoe_ft, open_ft, *,
              hole_in: float = HOLE_IN, pipe_in: float = PIPE_IN) -> dict:
    """One cell of the ``kick`` table (TD = shoe + open length).

    NumPy scalars are converted to plain floats first, so a NumPy integer
    cannot wrap around in the module's squares. A boolean (Python or NumPy),
    text, a NumPy time value or an array with dimensions raises TypeError, as
    the module does (``validate.real``); NaN and infinity give an ``invalid``
    or NaN row.
    """
    shoe, open_ = _as_float("shoe_ft", shoe_ft), _as_float("open_ft", open_ft)
    return _evaluate(_as_float("mw_ppg", mw_ppg), _as_float("rho_ppg", rho_ppg),
                     _as_float("fg_ppg", fg_ppg), _as_float("ki_ppg", ki_ppg),
                     shoe, shoe + open_, _as_float("hole_in", hole_in),
                     _as_float("pipe_in", pipe_in))


def geometry_cell(mw_ppg, rho_ppg, fg_ppg, ki_ppg, shoe_ft, td_ft, hole_in, pipe_in) -> dict:
    """One cell of the ``geometry`` table (TD and hole and pipe are axes); see :func:`kick_cell`."""
    return _evaluate(_as_float("mw_ppg", mw_ppg), _as_float("rho_ppg", rho_ppg),
                     _as_float("fg_ppg", fg_ppg), _as_float("ki_ppg", ki_ppg),
                     _as_float("shoe_ft", shoe_ft), _as_float("td_ft", td_ft),
                     _as_float("hole_in", hole_in), _as_float("pipe_in", pipe_in))


_CELLS = {"kick": kick_cell, "geometry": geometry_cell}


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: Optional[bool] = None,
    max_cells: Optional[int] = None,
    h_tol: float = 0.1,
) -> Table:
    """Sweep one of :data:`TABLES`; ``grid`` overrides axis values by name.

    The ``kick`` table refines where a flag flips between neighbours (the
    "no tolerance" boundary and the refusal boundary) or the height as a
    fraction of the open hole changes by more than ``h_tol``. The
    ``geometry`` table is not refined unless ``refine=True``.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if refine is None:
        refine = name == "kick"
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    over = dict(grid or {})
    unknown = set(over) - set(_TABLE_AXES[name])
    if unknown:
        raise KeyError(f"unknown axes {sorted(unknown)} for table {name!r}")
    g = {a: list(over.get(a, v)) for a, v in _TABLE_AXES[name].items()}
    fixed = {"hole_in": HOLE_IN, "pipe_in": PIPE_IN} if name == "kick" else {}
    table = sweep(_CELLS[name], g, fixed, flags=FLAGS, refine_tol={"h_over_open": h_tol},
                  refine=refine, max_cells=max_cells)
    table.meta.update({
        "table": name,
        "function": "digitalmodel.well.drilling.casing_seats.kick_tolerance",
        "minimum_volume_bbl": 0.0,
        "ppg_to_psi_per_ft": PPG_TO_PSI_PER_FT,
        "annular_capacity_divisor": ANNULAR_CAPACITY_DIVISOR,
        "units": {"*_ppg": "ppg (EMW)", "*_ft": "ft TVD", "*_in": "in",
                  "volume_bbl": "bbl", "shoe_margin_psi": "psi"},
    })
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None) -> dict:
    """Both tables, keyed by name (the ``geometry`` table is never refined)."""
    caps = dict(MAX_CELLS)
    caps.update(max_cells or {})
    return {
        "kick": build_table("kick", refine=refine, max_cells=caps["kick"]),
        "geometry": build_table("geometry", refine=False, max_cells=caps["geometry"]),
    }


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
def _close(a: float, b: float, abs_tol: float = 0.0) -> bool:
    return math.isclose(a, b, rel_tol=REL_TOL, abs_tol=abs_tol)


def _skip(r) -> bool:
    return bool(r["invalid"]) or bool(r["refused"])


def _finite(r) -> bool:
    return _skip(r) or all(math.isfinite(r[c]) for c in _NAN_OUT)


def _zero_margin(r) -> bool:
    if r["invalid"] or r["fg_ppg"] != r["mw_ppg"]:
        return True
    return (not r["refused"]) and r["volume_bbl"] == 0.0 and bool(r["no_tolerance"])


def _no_tolerance_iff_zero(r) -> bool:
    return _skip(r) or bool(r["no_tolerance"]) == (r["volume_bbl"] == 0.0)


def _margin_demand(r) -> tuple:
    """Shoe margin shoe (FG - MW) and demand TD KI, in ft ppg, from the row inputs."""
    return r["shoe_ft"] * (r["fg_ppg"] - r["mw_ppg"]), r["td_ft"] * r["ki_ppg"]


def _no_tolerance_iff_ki0(r) -> bool:
    """KI >= KI0 is margin <= demand, judged by ``within_limit`` as the module does."""
    if _skip(r):
        return True
    return bool(r["no_tolerance"]) == within_limit(*_margin_demand(r))


def _hole(r) -> tuple:
    return r["hole_in"], r["pipe_in"]


def _volume_is_height_times_capacity(r) -> bool:
    if _skip(r):
        return True
    h, p = _hole(r)
    cap = (h * h - p * p) / ANNULAR_CAPACITY_DIVISOR
    return (_close(r["capacity_bbl_ft"], cap)
            and _close(r["volume_bbl"], r["influx_height_ft"] * cap, abs_tol=1e-12)
            and r["influx_height_ft"] < r["open_hole_ft"])


def _refused_iff_reaches_shoe(r) -> bool:
    if r["invalid"]:
        return True
    reaches = within_limit(r["open_hole_ft"], r["formula_height_ft"])
    return bool(r["refused"]) == reaches


def _ki0_and_margin(r) -> bool:
    if _skip(r):
        return True
    m = r["shoe_ft"] * (r["fg_ppg"] - r["mw_ppg"])
    return (_close(r["ki0_ppg"], m / r["td_ft"], abs_tol=1e-12)
            and _close(r["shoe_margin_psi"], PPG_TO_PSI_PER_FT * m, abs_tol=1e-9))


def _signed_height_agrees(r) -> bool:
    """The smooth column agrees with the module: = H where 0 < H, <= 0 where none."""
    if r["invalid"]:
        return True
    s = r["signed_height_ft"]
    if r["refused"]:
        return s == r["formula_height_ft"] and within_limit(r["open_hole_ft"], s)
    if r["no_tolerance"]:
        # the module gives no height where margin <= demand to 1e-9 relative
        # (within_limit); allow that, doubled for the rounding of (KI0 - KI) TD
        m, d = _margin_demand(r)
        return s * (r["mw_ppg"] - r["rho_ppg"]) <= 2 * REL_TOL * max(abs(m), abs(d))
    return _close(s, r["influx_height_ft"], abs_tol=1e-9)


def invariants(name: str) -> list:
    """The declared invariants of table ``name`` (module docstring, items 1-12)."""
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    v = "volume_bbl"
    out = [
        RowRule("finite outputs where valid", _finite,
                lambda r: repr({c: r[c] for c in _NAN_OUT})),
        Monotone(v, "fg_ppg", "non_decreasing", name="stronger shoe never lowers the volume"),
        Monotone(v, "mw_ppg", "non_increasing", name="heavier mud never raises the volume"),
        RowRule("zero margin gives zero tolerance", _zero_margin,
                lambda r: f"volume {r['volume_bbl']!r} status {r['status']!r}"),
        Monotone(v, "ki_ppg", "non_increasing", name="higher kick intensity never raises the volume"),
        Monotone(v, "rho_ppg", "non_decreasing", name="denser influx never lowers the volume"),
        RowRule("no tolerance exactly where the volume is 0", _no_tolerance_iff_zero,
                lambda r: f"volume {r['volume_bbl']!r} status {r['status']!r}"),
        RowRule("no tolerance exactly where KI >= KI0", _no_tolerance_iff_ki0,
                lambda r: f"ki {r['ki_ppg']!r} ki0 {r['ki0_ppg']!r} status {r['status']!r}"),
        RowRule("volume = height x capacity, height below open hole",
                _volume_is_height_times_capacity,
                lambda r: f"V {r['volume_bbl']!r} H {r['influx_height_ft']!r} "
                          f"cap {r['capacity_bbl_ft']!r} open {r['open_hole_ft']!r}"),
        RowRule("refused exactly where the formula height reaches the shoe",
                _refused_iff_reaches_shoe,
                lambda r: f"H {r['formula_height_ft']!r} open {r['open_hole_ft']!r} "
                          f"refused {r['refused']!r}"),
        RowRule("KI0 and shoe margin match the hand forms", _ki0_and_margin,
                lambda r: f"ki0 {r['ki0_ppg']!r} margin {r['shoe_margin_psi']!r}"),
        RowRule("signed height agrees with the module height", _signed_height_agrees,
                lambda r: f"signed {r['signed_height_ft']!r} H {r['influx_height_ft']!r} "
                          f"status {r['status']!r}"),
    ]
    if name == "kick":
        out.append(Monotone(v, "open_ft", "non_increasing",
                            name="longer open hole never raises the volume"))
    else:
        out += [
            Monotone(v, "td_ft", "non_increasing", name="deeper TD never raises the volume"),
            Monotone(v, "shoe_ft", "non_decreasing",
                     name="deeper shoe at the same TD never lowers the volume"),
            Monotone("influx_height_ft", "hole_in", "non_increasing", rel_tol=1e-12,
                     name="height does not rise with hole diameter"),
            Monotone("influx_height_ft", "hole_in", "non_decreasing", rel_tol=1e-12,
                     name="height does not fall with hole diameter"),
            Monotone("influx_height_ft", "pipe_in", "non_increasing", rel_tol=1e-12,
                     name="height does not rise with pipe diameter"),
            Monotone("influx_height_ft", "pipe_in", "non_decreasing", rel_tol=1e-12,
                     name="height does not fall with pipe diameter"),
            Monotone(v, "hole_in", "non_decreasing", name="bigger hole never lowers the volume"),
            Monotone(v, "pipe_in", "non_increasing", name="bigger pipe never raises the volume"),
        ]
    return out


# ---------------------------------------------------------------------------
# Unusual inputs, called on the module function directly (not through a cell,
# which converts every input to a plain float first)
# ---------------------------------------------------------------------------
_PROBE_BASE = {"shoe_ft": 8800.0, "bottom_ft": 12000.0, "mw_ppg": 15.5, "fg_ppg": 16.0,
               "rho_ppg": 2.0, "ki_ppg": 0.25, "hole_in": 8.5, "pipe_in": 5.0, "vmin_bbl": 0.0}

#: Issue numbers of the module faults the probes found, both fixed on main
#: (c2668caf7, dc5473bfb). A probe that is not as expected must name one of these.
KNOWN_CAUSES = {
    "boolean": 6385,
    "overflow": 6386,
}


def _probe_cases() -> list:
    import numpy as np  # local: the tables need only the standard library

    out = []
    for field in ("shoe_ft", "bottom_ft", "mw_ppg", "fg_ppg", "rho_ppg", "ki_ppg", "hole_in",
                  "pipe_in", "vmin_bbl"):
        for bad in (math.nan, math.inf, -math.inf, -1.0):
            out.append((f"{field}={bad!r}", {field: bad}, "refuse", None))
    for field in ("mw_ppg", "fg_ppg", "bottom_ft", "hole_in", "pipe_in"):
        out.append((f"{field}=0", {field: 0.0}, "refuse", None))
    out += [
        ("shoe_ft=0 (shoe at the datum)", {"shoe_ft": 0.0, "ki_ppg": 0.0}, "accept", None),
        ("rho_ppg=0", {"rho_ppg": 0.0}, "accept", None),
        ("ki_ppg=0", {"ki_ppg": 0.0}, "accept", None),
        ("rho_ppg = mw_ppg", {"rho_ppg": 15.5}, "refuse", None),
        ("pipe_in = hole_in", {"pipe_in": 8.5}, "refuse", None),
        ("shoe_ft = bottom_ft", {"shoe_ft": 12000.0}, "refuse", None),
        ("NumPy int64/int32/float32 inputs", {
            "shoe_ft": np.int64(8800), "bottom_ft": np.int64(12000), "fg_ppg": np.int64(16),
            "rho_ppg": np.int64(2), "ki_ppg": np.float32(0.25), "hole_in": np.int64(9),
            "pipe_in": np.int32(5)}, "accept", None),
        ("hole_in=True", {"hole_in": True, "pipe_in": 0.5}, "refuse", "boolean"),
        ("pipe_in=True", {"pipe_in": True}, "refuse", "boolean"),
        ("ki_ppg=True", {"ki_ppg": True}, "refuse", "boolean"),
        ("ki_ppg=False", {"ki_ppg": False}, "refuse", "boolean"),
        ("rho_ppg=True", {"rho_ppg": True}, "refuse", "boolean"),
        ("vmin_bbl=True", {"vmin_bbl": True}, "refuse", "boolean"),
        ("hole_in=numpy.True_", {"hole_in": np.True_, "pipe_in": 0.5}, "refuse", "boolean"),
        ("hole_in=1e160", {"hole_in": 1e160}, "refuse", "overflow"),
        ("hole_in=numpy.float64(1e200)", {"hole_in": np.float64(1e200)}, "refuse", "overflow"),
        # a finite volume is right here; the fault was a wrapped (negative) square
        ("hole_in=numpy.int64(4e9), pipe_in=numpy.int64(5)",
         {"hole_in": np.int64(4_000_000_000), "pipe_in": np.int64(5)}, "accept", "overflow"),
    ]
    return out


def run_probes() -> list:
    """Call ``kick_tolerance`` on unusual inputs; one record per probe.

    ``outcome`` is ``"refuse"`` (ValueError, including the refusal of an
    influx reaching the shoe, or TypeError, the module's refusal of a
    boolean), ``"error"`` (any other exception) or
    ``"accept"`` (a result). An accepted result with a non-finite or negative
    volume is recorded as ``"accept-bad"``. ``as_expected`` compares the
    outcome with the expected one; ``cause`` names the known cause
    (:data:`KNOWN_CAUSES`) of a probe whose outcome is not the expected one.
    """
    import warnings

    records = []
    for label, change, expected, cause in _probe_cases():
        p = {**_PROBE_BASE, **change}
        rec = {"probe": label, "expected": expected, "cause": cause}
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", RuntimeWarning)
                section = CasingSection(p["shoe_ft"], p["bottom_ft"], p["mw_ppg"], p["mw_ppg"],
                                        p["fg_ppg"], "fracture_gradient")
                k = kick_tolerance(
                    section, influx_density_ppg=p["rho_ppg"], hole_diameter_in=p["hole_in"],
                    pipe_diameter_in=p["pipe_in"], design_kick_intensity_ppg=p["ki_ppg"],
                    minimum_volume_bbl=p["vmin_bbl"], influx_density_basis=_BASIS,
                    kick_intensity_basis=_BASIS, minimum_volume_basis=_BASIS)
            vol = float(k.volume_bbl)
            ok = math.isfinite(vol) and vol >= 0.0
            rec.update({"outcome": "accept" if ok else "accept-bad", "volume_bbl": vol,
                        "status": k.status, "passes": bool(k.passes)})
        except (ValueError, TypeError) as e:
            rec.update({"outcome": "refuse", "error": f"{type(e).__name__}: {e}"[:160]})
        except Exception as e:  # noqa: BLE001 - a probe records any other error
            rec.update({"outcome": "error", "error": f"{type(e).__name__}: {e}"[:160]})
        rec["as_expected"] = rec["outcome"] == expected
        records.append(rec)
    return records


def lookup_kick(table: Table, outputs: Optional[Sequence[str]] = None, *,
                td_ft: Optional[float] = None, **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` with input checks.

    For the ``kick`` table, give ``td_ft`` instead of ``open_ft`` if you like;
    it is converted to ``open_ft = td_ft - shoe_ft``. NumPy scalars are
    accepted; a missing, non-finite or boolean input is refused. Any other key
    (``hole_in``, ``pipe_in``) is passed on, so :func:`lookup` refuses one that
    differs from the table's fixed value or that the table does not hold.
    Without ``outputs``, every output except :data:`REFUSED_ONLY_OUTPUTS` is
    returned (``margin_filled_psi`` is NaN outside refused cells). Trusted
    off-node volumes and intensities use the cell calculation.
    """
    if td_ft is not None and "open_ft" in table.inputs:
        if "open_ft" in point:
            raise ValueError("give td_ft or open_ft, not both")
        if "shoe_ft" not in point:
            raise KeyError("td_ft needs shoe_ft")
        point = {**point, "open_ft": _clean("td_ft", td_ft) - _clean("shoe_ft", point["shoe_ft"])}
    elif td_ft is not None:
        point = {**point, "td_ft": td_ft}
    clean = {}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = _clean(a, point[a])
    for k, v in point.items():
        if k not in clean:
            clean[k] = _clean(k, v)
    if outputs is None:
        outputs = [c for c in table.outputs if c not in REFUSED_ONLY_OUTPUTS]
    result = lookup(table, clean, outputs)
    # Height divides by the density difference and KI0 divides by TD.
    # Only the available margin is multilinear in the swept coordinates.
    if (result.trusted and set(result.values) != {"available_ft_ppg"}
            and any(clean[a] not in table.axes[a] for a in table.inputs)):
        result.apply_cell(_CELLS[table.meta["table"]](**clean))
    return result


def kick_volume(table: Table, *, mw_ppg, rho_ppg, fg_ppg, ki_ppg, shoe_ft, td_ft,
                hole_in, pipe_in) -> dict:
    """Kick tolerance from the ``kick`` table at any point and any hole and pipe.

    Interpolates ``available_ft_ppg`` = shoe (FG - MW) - TD KI. It is linear in
    each of shoe, open length, FG, MW and KI separately and does not depend on
    the influx density, so multilinear interpolation reproduces it to
    rounding, whatever regime the cell corners are in. The reported height is
    that over (MW - rho) at the point.

    The regime is decided with the module's own tests on the point's inputs,
    not on the interpolated value, so a rounding residue cannot change it:
    no tolerance where the margin shoe (FG - MW) is within the demand TD KI
    (``within_limit``, 1e-9 relative); refused where the open hole TD - shoe
    is within the height (margin - demand) / (MW - rho); else volume =
    height x (hole^2 - pipe^2) / 1029.4. As in the module, a capacity or
    volume that is not finite raises ValueError. ``near_boundary`` is True
    when the enclosing cell holds more than one regime; ``trusted`` is False
    outside the grid.

    Accepted inputs: finite real numbers (Python or NumPy, not booleans) with
    0 < pipe_in < hole_in, 0 <= rho_ppg < mw_ppg (not within rounding of it),
    fg_ppg > 0, ki_ppg >= 0 and 0 <= shoe_ft < td_ft, the domain of the
    module's ``kick_tolerance``; anything else raises ValueError or TypeError
    before the table is read. Points beyond the grid are clamped and flagged.
    """
    h, p = _clean("hole_in", hole_in), _clean("pipe_in", pipe_in)
    if not 0.0 < p < h:
        raise ValueError("need 0 < pipe_in < hole_in")
    mw, rho = _clean("mw_ppg", mw_ppg), _clean("rho_ppg", rho_ppg)
    if not 0.0 <= rho < mw:
        raise ValueError("need 0 <= rho_ppg < mw_ppg")
    # The requested point must lie in the module's own domain before any
    # interpolated or direct margin is used (kick_tolerance in casing_seats).
    validate.positive("mw_ppg", mw)
    validate.positive("fg_ppg", _clean("fg_ppg", fg_ppg))
    validate.non_negative("ki_ppg", _clean("ki_ppg", ki_ppg))
    if validate.non_negative("shoe_ft", _clean("shoe_ft", shoe_ft)) >= validate.positive(
            "td_ft", _clean("td_ft", td_ft)):
        raise ValueError("need shoe_ft < td_ft")
    if within_limit(mw, rho):
        raise ValueError("influx density must be below mud weight")
    r = lookup_kick(table, ["available_ft_ppg"], mw_ppg=mw, rho_ppg=rho, fg_ppg=fg_ppg,
                    ki_ppg=ki_ppg, shoe_ft=shoe_ft, td_ft=td_ft)
    s = r.values["available_ft_ppg"] / (mw - rho)
    shoe, td = _clean("shoe_ft", shoe_ft), _clean("td_ft", td_ft)
    margin = shoe * (_clean("fg_ppg", fg_ppg) - mw)
    demand = td * _clean("ki_ppg", ki_ppg)
    if not math.isfinite(s):
        # A neighbouring invalid density leaves no interpolable margin.
        s = (margin - demand) / (mw - rho)
    no_height = within_limit(margin, demand)
    direct_height = 0.0 if no_height else (margin - demand) / (mw - rho)
    if within_limit(td - shoe, direct_height):
        return {"status": "refused: influx reaches shoe", "influx_height_ft": math.nan,
                "volume_bbl": math.nan, "signed_height_ft": s,
                "near_boundary": bool(r.flag_boundary), "trusted": not r.outside_grid,
                "outside_grid": r.outside_grid}
    capacity = (h * h - p * p) / ANNULAR_CAPACITY_DIVISOR
    if no_height:
        status, height = "no tolerance", 0.0
    else:
        status, height = "tolerance", max(s, 0.0)
    volume = height * capacity
    if not (math.isfinite(capacity) and math.isfinite(volume)):
        raise ValueError("annular capacity or influx volume is not finite")
    return {"status": status, "influx_height_ft": height, "volume_bbl": volume,
            "signed_height_ft": s, "near_boundary": bool(r.flag_boundary),
            "trusted": not r.outside_grid, "outside_grid": r.outside_grid}


def _as_float(name: str, value) -> float:
    """A real scalar as float, through the module's own check (``validate.real``).

    Refuses booleans (with a "boolean" message), text, time values (``timedelta64``,
    ``datetime64``), arrays with dimensions and complex numbers with TypeError, as
    the module does. Accepts Python and NumPy integers and floats and 0-d numeric
    arrays. NaN passes, so a cell gives its ``invalid`` row.
    """
    if isinstance(value, bool) or type(value).__name__ == "bool_":
        raise TypeError(f"{name} must be a number, not a boolean")
    return validate.real(name, value)


def _clean(name: str, value) -> float:
    """:func:`_as_float`, refusing NaN and infinity with ValueError (``validate.finite``)."""
    _as_float(name, value)
    return validate.finite(name, value)

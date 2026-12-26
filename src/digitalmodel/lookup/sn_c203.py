"""Lookup table: DNV-RP-C203 S-N fatigue life of welded plate (pilot P14, module 4).

Each cell calls :func:`digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck`
(the module behind the MCP ``sn_fatigue_life`` tool) once per environment, with a
one-bin histogram. No S-N formula is repeated here. The table is swept over

* nominal stress range ``stress_range`` from 1 to 1000 MPa (log spaced),
* plate thickness ``thickness_mm`` from 3 to 200 mm,
* stress concentration factor ``scf`` from 1 to 5,

for one curve class per table (:data:`CLASSES`, the 14 classes of the 2011 Tables
2-1 to 2-3). Every cell holds the result for all three environments (air,
seawater with cathodic protection, free corrosion), so the environment order
can be checked cell by cell.

The module has no SCF input. The table passes the hot-spot stress range
``scf * stress_range`` as the stress range of the bin, which is how a hot-spot
stress enters the S-N check.

Below 10,000 allowable cycles the module refuses the histogram (``ValueError``).
There the cell takes the allowable cycles of the same library curve
(:func:`digitalmodel.fatigue.sn_library.get_library_curve`) at the same
thickness-corrected stress (:func:`digitalmodel.fatigue.damage.thickness_correction`),
and its ``refused_<env>`` flag is set. Those cells are reported apart from the rest.

The pass flag ``pass_<env>`` is the module's own PASS for :data:`N_DESIGN`
cycles over one block (design life = block length, allowable damage 1), so it
is PASS exactly when the allowable cycles reach :data:`N_DESIGN`.

Invariants (physical expectations of an S-N life):

1. life does not rise with stress range;
2. life does not rise with SCF;
3. life does not rise with plate thickness (above the 25 mm reference thicker
   is never better; at and below it the life is flat);
4. free corrosion never gives more life than seawater with CP, which never
   gives more life than air, at the same class and inputs (checked as free
   corrosion against CP, CP against air and free corrosion against air).
   This is a proposed check, not a rule of DNV-RP-C203: the published 2011
   B1 and B2 curves break it below 1e5 cycles (#6186);
5. no NaN or infinite life.
"""

from __future__ import annotations

import functools
import math
import warnings
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.fatigue.damage import thickness_correction
from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.fatigue.weld_fatigue_quickcheck import StressBin, weld_fatigue_quickcheck
from digitalmodel.lookup.invariants import Monotone, NoNaN, NotAbove
from digitalmodel.lookup.table import Table, lookup, sweep

__all__ = [
    "CLASSES",
    "ENVIRONMENTS",
    "ENV_KEYS",
    "N_DESIGN",
    "SCREEN_FLOOR_CYCLES",
    "T_REF_MM",
    "FLAGS",
    "STRESS_AXIS",
    "THICKNESS_AXIS",
    "SCF_AXIS",
    "sn_cell",
    "boundary_probes",
    "build_table",
    "sn_invariants",
    "sn_lookup",
]

CLASSES: tuple[str, ...] = tuple(c203.CLASSES)
ENVIRONMENTS: tuple[str, ...] = ("air", "seawater_cp", "free_corrosion")
#: Column suffix per environment.
ENV_KEYS: Mapping[str, str] = {"air": "air", "seawater_cp": "cp", "free_corrosion": "fc"}
#: Cycles of the one-bin demand behind the pass flag.
N_DESIGN = 2.0e6
#: The module refuses a bin below this many allowable cycles.
SCREEN_FLOOR_CYCLES = 1.0e4
T_REF_MM = float(c203.T_REF_WELDED_MM)

FLAGS: tuple[str, ...] = tuple(
    f"{kind}_{e}" for e in ENV_KEYS.values() for kind in ("pass", "refused", "second_segment")
) + ("thickness_corrected",)

#: Base grid. Stress: 10 values per decade from 1 to 1000 MPa.
STRESS_AXIS: tuple[float, ...] = tuple(round(10 ** (i / 10), 6) for i in range(31))
THICKNESS_AXIS: tuple[float, ...] = (3, 6, 10, 16, 20, 25, 30, 40, 50, 60, 80, 100, 150, 200)
SCF_AXIS: tuple[float, ...] = (1.0, 1.25, 1.5, 2.0, 3.0, 4.0, 5.0)


@functools.lru_cache(maxsize=None)
def _curve(weld_class: str, environment: str):
    return get_library_curve(f"DNV-RP-C203:{weld_class}:{environment}")


def _k(weld_class: str) -> float:
    return float(c203.BILINEAR[weld_class].k)


def _one(weld_class: str, environment: str, hot_spot: float, thickness_mm: float) -> dict:
    """Module result for one environment; the library curve where the module refuses."""
    try:
        res = weld_fatigue_quickcheck(
            [StressBin(hot_spot, N_DESIGN)],
            weld_class,
            environment=environment,
            thickness_mm=thickness_mm,
            design_life_years=1.0,
            block_years=1.0,
            allowable_damage=1.0,
        )
    except ValueError as exc:
        if "low-cycle" not in str(exc):
            raise
        applied = hot_spot
        if thickness_mm > T_REF_MM:
            applied = float(
                thickness_correction(np.array([hot_spot]), thickness_mm, T_REF_MM, _k(weld_class))[0]
            )
        n = float(_curve(weld_class, environment).cycles(applied))
        return {"N": n, "applied": applied, "passed": False, "refused": True}
    b = res.bins.iloc[0]
    return {
        "N": float(b["allowable_cycles"]),
        "applied": float(b["applied_stress_range"]),
        "passed": res.pass_fail == "PASS",  # nosec B105 # Fatigue status, not a credential.
        "refused": False,
    }


def sn_cell(
    stress_range: float,
    thickness_mm: float,
    scf: float,
    *,
    weld_class: str,
) -> dict:
    """One table cell: the module's allowable cycles in all three environments."""
    weld_class = str(weld_class).upper()
    if weld_class not in c203.BILINEAR:
        raise ValueError(f"unknown DNV-RP-C203 class {weld_class!r}; use one of {CLASSES}")
    for name, value in (("stress_range", stress_range), ("thickness_mm", thickness_mm), ("scf", scf)):
        if not np.isscalar(value) or np.asarray(value).dtype.kind not in "iuf":
            raise TypeError(f"{name} must be a real number")
    s, t, f = float(stress_range), float(thickness_mm), float(scf)
    for name, v in (("stress_range", s), ("thickness_mm", t), ("scf", f)):
        if not math.isfinite(v) or v <= 0:
            raise ValueError(f"{name} must be finite and positive, got {v!r}")
    hot = s * f
    row: dict = {"hot_spot_stress": hot}
    for env, key in ENV_KEYS.items():
        r = _one(weld_class, env, hot, t)
        knee = _curve(weld_class, env).slope_change_stress
        row[f"N_{key}"] = r["N"]
        row[f"log10_N_{key}"] = math.log10(r["N"]) if r["N"] > 0 else math.nan
        row[f"pass_{key}"] = r["passed"]
        row[f"refused_{key}"] = r["refused"]
        row[f"second_segment_{key}"] = knee is not None and r["applied"] < knee
        row["applied_stress"] = r["applied"]
    row["thickness_corrected"] = t > T_REF_MM
    return row


def _stress_at(weld_class: str, environment: str, n: float) -> float:
    """Applied stress range at ``n`` allowable cycles on the library curve (probe only)."""
    c = _curve(weld_class, environment)
    knee = c.switch_stress
    if knee is not None and c.log_a2 is not None and n > c.cycles(knee):
        return 10 ** ((c.log_a2 - math.log10(n)) / c.m2)
    return 10 ** ((c.log_a1 - math.log10(n)) / c.m1)


def boundary_probes(weld_class: str) -> dict:
    """Stress ranges where the module changes behaviour (SCF 1, t <= 25 mm).

    For each environment: the knee stress and one part in 1e9 below it (a
    bilinear curve only), the stress at :data:`N_DESIGN` cycles (the pass edge)
    and at :data:`SCREEN_FLOOR_CYCLES` cycles (the refusal edge). These are
    added to the stress axis so the grid holds the exact edges; the refinement
    cannot reach a step that is 0.15 % wide from 10 values per decade.
    """
    weld_class = weld_class.upper()
    out = {}
    for env, key in ENV_KEYS.items():
        knee = _curve(weld_class, env).switch_stress
        if knee is not None:
            out[f"knee_{key}"] = float(knee)
            out[f"knee_{key}_below"] = float(knee) * (1 - 1e-9)
        out[f"pass_edge_{key}"] = _stress_at(weld_class, env, N_DESIGN)
        out[f"floor_{key}"] = _stress_at(weld_class, env, SCREEN_FLOOR_CYCLES)
    return out


def build_table(
    weld_class: str,
    stress: Sequence[float] = STRESS_AXIS,
    thickness: Sequence[float] = THICKNESS_AXIS,
    scf: Sequence[float] = SCF_AXIS,
    *,
    probes: bool = True,
    refine: bool = True,
    max_cells: int = 20_000,
    max_passes: int = 4,
    log10_tol: float = 0.5,
) -> Table:
    """Sweep :func:`sn_cell` for one class; refine where a flag flips or log10 N jumps."""
    weld_class = weld_class.upper()
    s_axis = set(float(v) for v in stress)
    if probes:
        lo, hi = min(s_axis), max(s_axis)
        s_axis |= {v for v in boundary_probes(weld_class).values() if lo <= v <= hi}
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        table = sweep(
            sn_cell,
            {"stress_range": sorted(s_axis), "thickness_mm": thickness, "scf": scf},
            fixed={"weld_class": weld_class},
            flags=FLAGS,
            refine_tol={f"log10_N_{k}": log10_tol for k in ENV_KEYS.values()},
            refine=refine,
            axis_scale={"stress_range": "log", "thickness_mm": "log", "scf": "log"},
            max_cells=max_cells,
            max_passes=max_passes,
        )
    table.meta.update(
        {
            "function": "digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck",
            "weld_class": weld_class,
            "edition": "DNV-RP-C203 (October 2011) values in digitalmodel.fatigue.c203_sn_tables",
            "n_design": N_DESIGN,
            "screen_floor_cycles": SCREEN_FLOOR_CYCLES,
            "t_ref_mm": T_REF_MM,
            "thickness_exponent_k": _k(weld_class),
        }
    )
    return table


_ENV_NAME = {"air": "air", "cp": "seawater with CP", "fc": "free corrosion"}


def sn_invariants() -> list:
    """The declared invariants of an S-N life table (relative tolerance 1e-9)."""
    inv: list = []
    for key, name in _ENV_NAME.items():
        col = f"N_{key}"
        inv.append(Monotone(col, "stress_range", name=f"life non-increasing in stress range ({name})"))
        inv.append(Monotone(col, "scf", name=f"life non-increasing in SCF ({name})"))
        inv.append(Monotone(col, "thickness_mm", name=f"life non-increasing in thickness ({name})"))
    inv.append(NotAbove("N_fc", "N_cp", name="free corrosion not above seawater with CP"))
    inv.append(NotAbove("N_cp", "N_air", name="seawater with CP not above air"))
    inv.append(NotAbove("N_fc", "N_air", name="free corrosion not above air"))
    inv.append(NoNaN([f"N_{k}" for k in ENV_KEYS.values()], name="no NaN"))
    return inv


def sn_lookup(
    tables: Mapping[str, Table],
    weld_class: str,
    environment: str,
    stress_range: float,
    thickness_mm: float,
    scf: float = 1.0,
) -> dict:
    """Allowable cycles from the tables: log10 N interpolated, with the trust flags.

    ``tables`` maps a class name to its table. The result is not to be trusted
    when ``trusted`` is False: the point is outside the grid or its cell spans
    a pass, refusal, knee or thickness-correction edge, or the life is not
    finite. A NaN, infinite, zero or negative input raises ``ValueError``.
    """
    key = ENV_KEYS.get(environment)
    if key is None:
        raise ValueError(f"unknown environment {environment!r}; use one of {ENVIRONMENTS}")
    table: Optional[Table] = tables.get(str(weld_class).upper())
    if table is None:
        raise KeyError(f"no table for class {weld_class!r}")
    point = {"stress_range": float(stress_range), "thickness_mm": float(thickness_mm), "scf": float(scf)}
    # NaN fails both range tests in the interpolation and gives a NaN weight, while
    # the corner flags still agree; refuse it here, as sn_cell does.
    for name, v in point.items():
        if not math.isfinite(v) or v <= 0:
            raise ValueError(f"{name} must be finite and positive, got {v!r}")
    lr = lookup(table, point, [f"log10_N_{key}"])
    log_n = float(lr.values[f"log10_N_{key}"])
    finite = math.isfinite(log_n)
    passes = lr.flags.get(f"pass_{key}")
    return {
        "allowable_cycles": 10**log_n,
        "log10_N": log_n,
        # A non-finite life is never trusted and never a PASS.
        "trusted": lr.trusted and finite,
        "outside_grid": lr.outside_grid,
        "flag_boundary": lr.flag_boundary,
        "passes": passes if finite else False,
        "refused": lr.flags.get(f"refused_{key}"),
    }

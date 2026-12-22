"""Worked lookup table: DNV-RP-F101 Part A single longitudinal defect.

The table sweeps :func:`digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf`
(the code is called, not re-implemented) over

* relative depth ``d/t`` from 0 to 0.95,
* normalised length ``L / sqrt(D t)`` from 0.1 to 20 (log spaced),
* slenderness ``D/t`` from 15 to 60,

for one steel (API 5L X65, SMTS from ``SMTS_PSI``) and the 2010-edition
normal safety class factors with relative depth sizing at StD[d/t] = 0.08
(gamma_m 0.74, gamma_d 1.27904, epsilon_d 1.00312 from the module's tables).

The invariants are physical expectations of a defect capacity:

1. the allowable pressure is not above the intact pressure of the same pipe;
2. it does not increase with deeper (``d/t``) or longer (``L``) defects;
3. it is zero, or carries an applicability flag, at and beyond the depth
   limit, where the factored depth gamma_d (d/t)* reaches 1 and the factored
   formula has no remaining ligament.

The depth limit is taken as reached when the factored depth is within
:data:`DEPTH_LIMIT_ROUNDOFF` of 1, so an adjusted depth one binary step below 1
counts as "at" the limit. "Zero" means not above :data:`ZERO_FRACTION` of the
intact pressure.
"""

from __future__ import annotations

import math
from typing import Optional, Sequence

from digitalmodel.asset_integrity.dnv_rp_f101 import (
    SMTS_PSI,
    dnv_f101_psf,
    epsilon_d_fractile,
    gamma_d_factor,
)
from digitalmodel.lookup.invariants import Monotone, NoNaN, NotAbove, RowRule
from digitalmodel.lookup.table import Table, sweep

__all__ = [
    "GRADE",
    "D_IN",
    "STD_REL_DEPTH",
    "f101_cell",
    "depth_axis",
    "length_axis",
    "slenderness_axis",
    "boundary_probes",
    "build_table",
    "review_cases",
    "f101_invariants",
]

GRADE = "X65"
SMTS = SMTS_PSI[GRADE]  # 77,600 psi
D_IN = 24.0  # outer diameter held fixed; t = D / (D/t)
EDITION = "2010"
SAFETY_CLASS = "normal"
MEASUREMENT = "relative"
STD_REL_DEPTH = 0.08
DEPTH_LIMIT_ROUNDOFF = 1e-12
ZERO_FRACTION = 1e-9

FLAGS = ("flagged", "beyond_depth_limit")


def _row(result) -> dict:
    det = result.details
    gd, eps, std = det["gamma_d"], det["epsilon_d"], det["std_rel_depth"]
    # Adjusted depth as the code forms it, before any clip: d/t + epsilon_d StD.
    dt_star = result.d_over_t + eps * std
    factored = gd * dt_star
    intact = result.intact_pressure_psi
    p = result.allowable_pressure_psi
    return {
        "p_allow_psi": p,
        "p_intact_psi": intact,
        "ratio": p / intact,
        "Q": result.Q,
        "gamma_m": det["gamma_m"],
        "gamma_d": gd,
        "epsilon_d": eps,
        "d_t_star": dt_star,
        "factored_depth": factored,
        "applicability_flags": "|".join(result.applicability.flags),
        "flagged": not result.applicability.ok,
        "beyond_depth_limit": factored >= 1.0 - DEPTH_LIMIT_ROUNDOFF,
    }


def f101_cell(
    d_t: float,
    L_ratio: float,
    D_t: float,
    *,
    D_in: float = D_IN,
    smts_psi: float = SMTS,
    std_rel_depth: float = STD_REL_DEPTH,
    edition: str = EDITION,
    safety_class: str = SAFETY_CLASS,
    measurement_method: str = MEASUREMENT,
) -> dict:
    """One table cell: ``dnv_f101_psf`` at normalised inputs.

    ``t = D/(D/t)``, ``d = (d/t) t`` and ``L = (L/sqrt(D t)) sqrt(D t)``.
    """
    t = D_in / D_t
    res = dnv_f101_psf(
        D_in,
        t,
        min(d_t * t, t),
        L_ratio * math.sqrt(D_in * t),
        smts_psi,
        std_rel_depth=std_rel_depth,
        edition=edition,
        safety_class=safety_class,
        measurement_method=measurement_method,
    )
    return _row(res)


def _factors(std_rel_depth: float = STD_REL_DEPTH) -> tuple[float, float]:
    gd = gamma_d_factor(std_rel_depth, SAFETY_CLASS, edition=EDITION)
    eps = epsilon_d_fractile(std_rel_depth)
    return gd, eps


def _solve_adjusted(target: float, shift: float) -> float:
    """``d`` with ``d + shift == target`` in binary floating point, if one exists."""
    d = target - shift
    for _ in range(8):
        s = d + shift
        if s == target:
            return d
        d = math.nextafter(d, -math.inf if s > target else math.inf)
    return target - shift


def _solve_factor(dt: float, std: float, target: float) -> float:
    """``eps`` with ``dt + eps * std == target`` in binary floating point."""
    eps = (target - dt) / std
    for _ in range(64):
        s = dt + eps * std
        if s == target:
            return eps
        eps = math.nextafter(eps, -math.inf if s > target else math.inf)
    raise ValueError(f"no epsilon gives {target!r} exactly")


def boundary_probes(std_rel_depth: float = STD_REL_DEPTH) -> dict:
    """d/t values at the code's recorded depth boundaries for these factors.

    * ``factored_depth_1``: gamma_d (d/t)* = 1 (and one binary step either side);
    * ``adjusted_0.999_clip``: (d/t)* = 0.999, where the code clips the depth;
    * ``adjusted_1_minus_ulp``: (d/t)* one binary step below 1 (roundoff case);
    * ``validity_0.85``: the d/t = 0.85 validity limit.
    """
    gd, eps = _factors(std_rel_depth)
    shift = eps * std_rel_depth
    lim = 1.0 / gd - shift
    return {
        "factored_depth_1_below": math.nextafter(lim, 0.0),
        "factored_depth_1": lim,
        "factored_depth_1_above": math.nextafter(lim, 1.0),
        "validity_0.85": 0.85,
        "adjusted_0.999_clip": 0.999 - shift,
        "adjusted_1_minus_ulp": _solve_adjusted(math.nextafter(1.0, 0.0), shift),
    }


def depth_axis(n: int = 20, probes: bool = True) -> list:
    """``n`` equal steps of d/t from 0 to 0.95, plus the boundary probes."""
    vals = [round(0.95 * i / (n - 1), 12) for i in range(n)]
    if probes:
        vals += list(boundary_probes().values())
    return sorted(set(vals))


def length_axis(n: int = 15) -> list:
    """``n`` log-spaced values of L/sqrt(D t) from 0.1 to 20."""
    lo, hi = math.log10(0.1), math.log10(20.0)
    return [10 ** (lo + (hi - lo) * i / (n - 1)) for i in range(n)]


def slenderness_axis(n: int = 4) -> list:
    """``n`` equal steps of D/t from 15 to 60."""
    return [15.0 + 45.0 * i / (n - 1) for i in range(n)]


def build_table(
    d_t: Optional[Sequence[float]] = None,
    L_ratio: Optional[Sequence[float]] = None,
    D_t: Optional[Sequence[float]] = None,
    *,
    refine: bool = True,
    max_cells: int = 20_000,
    ratio_tol: float = 0.05,
) -> Table:
    """Sweep the F101 Part A allowable pressure (defaults: the full grid).

    Refinement inserts midpoints where neighbouring ``p_allow/p_intact``
    differ by more than ``ratio_tol`` or a flag flips, up to ``max_cells``.
    """
    grid = {
        "d_t": list(d_t) if d_t is not None else depth_axis(),
        "L_ratio": list(L_ratio) if L_ratio is not None else length_axis(),
        "D_t": list(D_t) if D_t is not None else slenderness_axis(),
    }
    table = sweep(
        f101_cell,
        grid,
        flags=FLAGS,
        refine_tol={"ratio": ratio_tol},
        refine=refine,
        axis_scale={"L_ratio": "log"},
        max_cells=max_cells,
    )
    table.meta.update(
        {
            "function": "digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf",
            "grade": GRADE,
            "smts_psi": SMTS,
            "D_in": D_IN,
            "edition": EDITION,
            "safety_class": SAFETY_CLASS,
            "measurement_method": MEASUREMENT,
            "std_rel_depth": STD_REL_DEPTH,
        }
    )
    return table


# ---------------------------------------------------------------------------
# The two counterexamples from the second review of #5749, run through the
# same invariants. Inputs in inches and psi; 25.4 mm/in, 145.0377377 psi/MPa.
# ---------------------------------------------------------------------------
_PSI_PER_MPA = 145.0377377


def review_cases() -> Table:
    """Rows for the #5749 review counterexamples (caller-given factors)."""
    mm = 1.0 / 25.4
    t_deep = 19.1 * mm
    cases = [
        # Old DEEP fixture: d = 0.80 t, L 60 mm, f_u 495.26 MPa, StD 0.075,
        # epsilon_d 1.0, gamma_m 0.85, gamma_d 1.275 (review: 4,380.47 psi
        # against an intact 3,457.17 psi).
        ("deep_fixture_4380", dict(
            D=812.8 * mm, t=t_deep, d=0.80 * t_deep, L=60.0 * mm,
            smts_psi=495.26 * _PSI_PER_MPA, std_rel_depth=0.075,
            gamma_m=0.85, gamma_d=1.275, epsilon_d=1.0)),
        # Round 2: D 20, t 0.5, d 0.4, L 0.2 in; f_u 70,000; StD 0.10;
        # gamma_m 0.85, gamma_d 1.0. epsilon_d 2.0 gives (d/t)* = 1.00.
        ("round2_adjusted_1", dict(
            D=20.0, t=0.5, d=0.4, L=0.2, smts_psi=70_000.0, std_rel_depth=0.10,
            gamma_m=0.85, gamma_d=1.0, epsilon_d=2.0)),
        # Same with epsilon_d chosen so (d/t)* is one binary step below 1.
        ("round2_adjusted_1_minus_ulp", dict(
            D=20.0, t=0.5, d=0.4, L=0.2, smts_psi=70_000.0, std_rel_depth=0.10,
            gamma_m=0.85, gamma_d=1.0,
            epsilon_d=_solve_factor(0.8, 0.10, math.nextafter(1.0, 0.0)))),
    ]
    rows = []
    for i, (name, kw) in enumerate(cases):
        D, t, d, L, f_u = kw.pop("D"), kw.pop("t"), kw.pop("d"), kw.pop("L"), kw.pop("smts_psi")
        res = dnv_f101_psf(D, t, d, L, f_u, **kw)
        rows.append({"case": float(i), "case_name": name, **_row(res)})
    return Table(rows, axes={"case": [r["case"] for r in rows]},
                 outputs=["p_allow_psi", "p_intact_psi", "ratio"], flags=FLAGS)


def _zero_or_flag(row) -> bool:
    if not row["beyond_depth_limit"]:
        return True
    return row["p_allow_psi"] <= ZERO_FRACTION * row["p_intact_psi"] or bool(row["flagged"])


def _describe_zero_or_flag(row) -> str:
    return (
        f"factored depth {row['factored_depth']:.17g} >= 1 but p_allow "
        f"{row['p_allow_psi']:.6g} psi with no applicability flag"
    )


def f101_invariants(with_axes: bool = True) -> list:
    """The declared F101 invariants (``with_axes=False`` drops the monotone pair)."""
    out = [
        NoNaN(["p_allow_psi", "p_intact_psi"]),
        NotAbove("p_allow_psi", "p_intact_psi", name="not above intact"),
        RowRule("zero or flag beyond depth limit", _zero_or_flag, _describe_zero_or_flag),
    ]
    if with_axes:
        out += [
            Monotone("p_allow_psi", "d_t", name="non-increasing in d/t"),
            Monotone("p_allow_psi", "L_ratio", name="non-increasing in L"),
        ]
    return out

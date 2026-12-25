"""Liner wrinkle screen for mechanically lined pipe over the reeling cycle (#5870).

The liner is taken as bonded to the host pipe (plane sections stay plane),
so its axial strain at the mean liner radius ``r_l = r_i - t_l / 2`` is
``kappa * y`` with ``|y| = r_l``. For each stage of
``reeling_stages.reeling_cycle_report`` the screen reports the compressive
strain on the reel intrados (compressed by a positive, reel-sense curvature)
and on the reel extrados (compressed by a reverse bend). A reverse bend can
therefore wrinkle the opposite side.

Wrinkle onset (default): the classical axisymmetric buckling strain of a
thin cylinder in axial compression, ``t / (r sqrt(3 (1 - nu^2)))``
(Lorenz-Timoshenko; Timoshenko and Gere, Theory of Elastic Stability, 2nd
ed., 1961, ch. 11; section number assumed). It ignores the outward support
of the host pipe, plasticity of the liner, geometric imperfections and the
liner-host grip, so it is an indicative estimate only; a qualified onset
strain (test or finite element) can be given as ``wrinkle_onset_strain``.

Not represented: internal pressure during reeling (the usual mitigation),
liner slip, ovalisation and the closing of a wrinkle on reverse bending.
"""

from __future__ import annotations

import math
from typing import Optional

import numpy as np

from digitalmodel.common import validate
from digitalmodel.pipelay.moment_curvature import TubeSection
from digitalmodel.pipelay.reeling_stages import _scalar, reeling_cycle_report

__all__ = ["classical_wrinkle_strain", "liner_wrinkle_screen"]


def classical_wrinkle_strain(
    thickness_m: float, mean_radius_m: float, poisson_ratio: float
) -> float:
    """Classical axial buckling strain ``t / (r sqrt(3 (1 - nu^2)))``.

    Accepted inputs: thickness and radius real, finite and positive;
    ``poisson_ratio`` in ``[0, 0.5)``.
    """
    t = _scalar(validate.positive, "thickness_m", thickness_m)
    r = _scalar(validate.positive, "mean_radius_m", mean_radius_m)
    nu = _scalar(
        lambda n, v: validate.in_range(n, v, 0.0, 0.5, high_inclusive=False),
        "poisson_ratio", poisson_ratio,
    )
    return t / (r * math.sqrt(3.0 * (1.0 - nu * nu)))


def liner_wrinkle_screen(
    section: TubeSection,
    liner_thickness_m: float,
    reel_radius_m: float,
    aligner_radius_m: float,
    hardening_ratio: float = 0.0,
    straightener_curvature_1_per_m: Optional[float] = None,
    aligner_same_sense: bool = True,
    reel_off_curvature_1_per_m: float = 0.0,
    liner_poisson_ratio: float = 0.3,
    wrinkle_onset_strain: Optional[float] = None,
) -> dict:
    """Liner compressive strain by stage and side, against a wrinkle onset.

    Accepted inputs: ``section`` a ``TubeSection`` (the host pipe);
    ``liner_thickness_m`` in ``(0, r_i)``; radii real, finite and positive;
    ``hardening_ratio`` in ``[0, 1)``; the two curvatures real and finite
    (``straightener_curvature_1_per_m=None`` selects the zero-residual
    setting); ``liner_poisson_ratio`` in ``[0, 0.5)``;
    ``wrinkle_onset_strain`` positive, or ``None`` for the classical
    estimate; ``aligner_same_sense`` a Python or NumPy boolean. Booleans (for
    numbers), NaN, infinities, None, text, complex, dates, times and masked
    values are refused.
    """
    if not isinstance(section, TubeSection):
        raise TypeError(f"section must be a TubeSection, got {type(section).__name__}")
    ri = section.inner_radius_m
    tl = _scalar(
        lambda n, v: validate.in_range(n, v, 0.0, ri, low_inclusive=False,
                                       high_inclusive=False),
        "liner_thickness_m", liner_thickness_m,
    )
    rr = _scalar(validate.positive, "reel_radius_m", reel_radius_m)
    ra = _scalar(validate.positive, "aligner_radius_m", aligner_radius_m)
    h = _scalar(
        lambda n, v: validate.in_range(n, v, 0.0, 1.0, high_inclusive=False),
        "hardening_ratio", hardening_ratio,
    )
    ks = (None if straightener_curvature_1_per_m is None else _scalar(
        validate.finite, "straightener_curvature_1_per_m", straightener_curvature_1_per_m))
    k_off = _scalar(validate.finite, "reel_off_curvature_1_per_m", reel_off_curvature_1_per_m)
    if not isinstance(aligner_same_sense, (bool, np.bool_)):
        raise TypeError(f"aligner_same_sense must be boolean, got {aligner_same_sense!r}")
    rl = ri - tl / 2.0
    onset = classical_wrinkle_strain(tl, rl, liner_poisson_ratio)
    basis = "classical thin-cylinder axial buckling (indicative)"
    if wrinkle_onset_strain is not None:
        onset = _scalar(validate.positive, "wrinkle_onset_strain", wrinkle_onset_strain)
        basis = "caller input"

    rep = reeling_cycle_report(section, rr, ra, h, ks, bool(aligner_same_sense), k_off)
    rows, sides, first = [], [], None
    for st in rep["stages"]:
        k = st["curvature_1_per_m"]
        intrados, extrados = max(k, 0.0) * rl, max(-k, 0.0) * rl
        util = max(intrados, extrados) / onset
        wrinkle = util > 1.0
        if wrinkle:
            first = first or st["stage"]
            side = "reel_intrados" if intrados > 0.0 else "reel_extrados"
            if side not in sides:
                sides.append(side)
        rows.append({
            "stage": st["stage"],
            "curvature_1_per_m": k,
            "reel_intrados_compressive_strain": intrados,
            "reel_extrados_compressive_strain": extrados,
            "utilisation": util,
            "wrinkle": wrinkle,
        })
    return {
        "liner_mean_radius_m": rl,
        "wrinkle_onset_strain": onset,
        "wrinkle_onset_basis": basis,
        "stages": rows,
        "peak_utilisation": max(r["utilisation"] for r in rows),
        "first_wrinkle_stage": first,
        "wrinkled_sides": sides,
        "straightener_curvature_1_per_m": rep["straightener_curvature_1_per_m"],
    }

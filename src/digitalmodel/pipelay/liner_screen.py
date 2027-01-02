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

With closed ends, internal pressure puts the section in axial tension
through the end-cap force ``N = p pi a^2``, where ``a`` is the liner bore
radius. The screen gives two estimates of the reduction in compression.

The wrinkle flag and ``utilisation`` use the uniform Lamé axial strain
``e_el = p a^2 (1 - 2 nu) / (E (b^2 - a^2))`` of a homogeneous closed
cylinder with outer radius ``b``, host ``E`` and liner ``nu``.

``utilisation_fully_plastic_relief`` uses the neutral-axis shift
``y0 = r_m sin(pi N / (2 N_p))`` towards the compressed side of a fully
plastic thin tube, with ``N_p = sigma_y pi (r_o^2 - r_i^2)`` and
``M / M_p = cos(pi N / (2 N_p))``. This estimate ignores the liner's
axial resistance and the hoop stress.

At fixed pressure the elastic relief is constant and the fully plastic
relief is ``|kappa| y0``. For ``y0 > 0``, elastic utilisation is lower or
equal below ``|kappa| = e_el / y0`` and higher or equal above it. Both
estimates floor compression at zero and coincide at zero pressure.
Neither models radial support from pressure.

Not represented: liner slip, ovalisation and the closing of a wrinkle on
reverse bending.
"""

from __future__ import annotations

import math
from typing import Optional

import numpy as np

from digitalmodel.common import validate
from digitalmodel.pipelay.moment_curvature import TubeSection
from digitalmodel.pipelay.reeling_stages import _scalar, reeling_cycle_report

__all__ = ["classical_wrinkle_strain", "end_cap_strain_relief", "liner_wrinkle_screen"]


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


def end_cap_strain_relief(
    section: TubeSection,
    liner_thickness_m: float,
    internal_pressure_pa: float,
    poisson_ratio: float = 0.3,
) -> dict:
    """Axial tension from the closed-end pressure force, as strain relief.

    Returns the pressure, the end-cap force, its ratio to the host squash load, the elastic
    uniform axial strain and the fully plastic neutral-axis shift (m).
    Accepted inputs: ``section`` a ``TubeSection``; ``liner_thickness_m`` in
    ``(0, r_i)``; ``internal_pressure_pa`` real, finite and non-negative, with
    the end-cap force not above the host squash load (``ValueError``);
    ``poisson_ratio`` in ``[0, 0.5)``.
    """
    if not isinstance(section, TubeSection):
        raise TypeError(f"section must be a TubeSection, got {type(section).__name__}")
    ri, ro = section.inner_radius_m, section.outer_radius_m
    tl = _scalar(
        lambda n, v: validate.in_range(n, v, 0.0, ri, low_inclusive=False,
                                       high_inclusive=False),
        "liner_thickness_m", liner_thickness_m,
    )
    p = _scalar(validate.non_negative, "internal_pressure_pa", internal_pressure_pa)
    nu = _scalar(
        lambda n, v: validate.in_range(n, v, 0.0, 0.5, high_inclusive=False),
        "poisson_ratio", poisson_ratio,
    )
    a = ri - tl
    force = p * math.pi * a * a
    squash = section.yield_stress_pa * math.pi * (ro * ro - ri * ri)
    ratio = force / squash
    if math.isclose(ratio, 1.0, rel_tol=1e-9):
        ratio = 1.0
    if ratio > 1.0:
        raise ValueError(f"end-cap force {force!r} N exceeds the host squash load {squash!r} N")
    elastic = p * a * a * (1.0 - 2.0 * nu) / (section.youngs_modulus_pa * (ro * ro - a * a))
    shift = (ro - section.wall_thickness_m / 2.0) * math.sin(math.pi * ratio / 2.0)
    return {"internal_pressure_pa": p, "end_cap_force_n": force, "force_ratio": ratio,
            "elastic_axial_strain": elastic, "plastic_neutral_axis_shift_m": shift}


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
    internal_pressure_pa: float = 0.0,
) -> dict:
    """Liner compressive strain by stage and side, against a wrinkle onset.

    Accepted inputs: ``section`` a ``TubeSection`` (the host pipe);
    ``liner_thickness_m`` in ``(0, r_i)``; radii real, finite and positive;
    ``hardening_ratio`` in ``[0, 1)``; the two curvatures real and finite
    (``straightener_curvature_1_per_m=None`` selects the zero-residual
    setting); ``liner_poisson_ratio`` in ``[0, 0.5)``;
    ``wrinkle_onset_strain`` positive, or ``None`` for the classical
    estimate; ``internal_pressure_pa`` as for ``end_cap_strain_relief``; ``aligner_same_sense`` a Python or NumPy boolean. Booleans (for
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

    relief = end_cap_strain_relief(section, tl, internal_pressure_pa, liner_poisson_ratio)
    e_el, y0 = relief["elastic_axial_strain"], relief["plastic_neutral_axis_shift_m"]
    rep = reeling_cycle_report(section, rr, ra, h, ks, bool(aligner_same_sense), k_off)
    rows, sides, first = [], [], None
    for st in rep["stages"]:
        k = st["curvature_1_per_m"]
        intrados, extrados = max(k * rl - e_el, 0.0), max(-k * rl - e_el, 0.0)
        util = max(intrados, extrados) / onset
        util_pl = max(abs(k) * (rl - y0), 0.0) / onset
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
            "utilisation_fully_plastic_relief": util_pl,
            "wrinkle": wrinkle,
        })
    return {
        "liner_mean_radius_m": rl,
        "internal_pressure_pa": relief["internal_pressure_pa"],
        "wrinkle_onset_strain": onset,
        "wrinkle_onset_basis": basis,
        "stages": rows,
        "peak_utilisation": max(r["utilisation"] for r in rows),
        "first_wrinkle_stage": first,
        "wrinkled_sides": sides,
        "straightener_curvature_1_per_m": rep["straightener_curvature_1_per_m"],
    }

"""
Axial force profile of a heated pipeline on a frictional seabed (SI).

First screening module for lateral buckling and pipeline walking (issue
#4896; gap note ``docs/domains/pipeline/lateral-buckling-walking-gap.md``).
It gives the friction force per length, the anchor length from a free end,
the short-line flag, the virtual anchor spacing between buckles and the
expansion fed into each buckle.

Sign convention, the same as the rest of this package: axial force is
positive in compression.  ``restrained_force_N`` is the fully restrained
effective force ``S_fr`` (for example from
:func:`~digitalmodel.subsea.pipeline.global_buckling.effective_driving_force`)
and ``post_buckle_force_N`` is the compressive force ``P_b`` that remains in
the line at a buckle.  End tensions are tensile magnitudes, zero or positive.

Every relation here is a force balance on a straight pipe with uniform
Coulomb axial friction ``f_a`` and linear-elastic axial stiffness ``EA``; the
docstrings show each balance ("derived here").  The method is the one
described in DNV-RP-F110 and the SAFEBUCK JIP guideline (virtual anchor
spacing, feed-in); those documents were not opened for this module, so no
clause is cited.  Friction is taken as fully mobilised and constant
(no breakout peak, no rate or drainage effect), the pipe is straight and level,
and the restrained force is uniform along the line.

No pass or fail verdict is given here.  These are screening quantities, not a
DNV-RP-F110 acceptance check.
"""
from __future__ import annotations

import math

from digitalmodel.common import validate as _v

__all__ = [
    "anchor_length",
    "feed_in_per_buckle",
    "friction_force_per_length",
    "is_short_line",
    "virtual_anchor_spacing",
]


def _check_positive(name: str, value: float) -> float:
    return _v.positive(name, value)


def _check_non_negative(name: str, value: float) -> float:
    return _v.non_negative(name, value)


def _check_result(name: str, value: float, *, nonzero: bool) -> float:
    """Refuse a result that overflowed, or underflowed to zero from nonzero inputs.

    Every input has passed its own finite and sign check, but a quotient or
    product of finite floats can still leave the float range (issue #6354).
    """
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite; the inputs give {value!r}")
    if nonzero and value == 0.0:
        raise ValueError(
            f"{name} underflowed to zero from nonzero inputs; it is not representable"
        )
    return value


def friction_force_per_length(
    submerged_weight_N_m: float, axial_friction: float
) -> float:
    """Axial friction force per unit length ``f_a`` [N/m].

        f_a = mu_a * W

    Coulomb friction on a pipe resting on the seabed: the normal force per
    length is the submerged weight ``W`` and the axial friction coefficient is
    ``mu_a`` (derived here).  Zero or negative weight or friction is refused,
    because the profile functions divide by ``f_a``.
    """
    weight = _check_positive("submerged_weight_N_m", submerged_weight_N_m)
    friction = _check_positive("axial_friction", axial_friction)
    return _check_result("friction_force_per_length", friction * weight, nonzero=True)


def anchor_length(
    restrained_force_N: float,
    friction_N_m: float,
    end_tension_N: float = 0.0,
) -> float:
    """Length [m] from a free end to the point of full restraint.

    Force balance on the length ``x`` from the end (derived here): the end
    carries the tension ``T`` (compression ``-T``) and friction adds
    ``f_a`` of compression per metre, so ``S(x) = -T + f_a x``.  Full
    restraint ``S(x) = S_fr`` is reached at

        L_a = (S_fr + T) / f_a

    With ``T = 0`` this is ``S_fr / f_a``.  The result is the length needed on
    an unlimited line; on a short line (:func:`is_short_line`) the two
    profiles meet before it is reached.
    """
    force = _check_non_negative("restrained_force_N", restrained_force_N)
    friction = _check_positive("friction_N_m", friction_N_m)
    tension = _check_non_negative("end_tension_N", end_tension_N)
    total = force + tension
    return _check_result("anchor_length", total / friction, nonzero=total > 0.0)


def is_short_line(
    restrained_force_N: float,
    friction_N_m: float,
    length_m: float,
    end_tensions_N: tuple[float, float] = (0.0, 0.0),
) -> bool:
    """True when friction cannot build full restraint anywhere on the line.

    The friction profiles rising from the two ends meet before either reaches
    ``S_fr`` when the line is shorter than the two anchor lengths together
    (derived here):

        short  <=>  L < L_a1 + L_a2 = (2 S_fr + T_1 + T_2) / f_a

    With zero end tensions this is ``f_a L / 2 < S_fr``.  At exactly
    ``f_a L / 2 = S_fr`` the restraint is just reached at mid-line, and the
    line is reported as long (``False``).  A short line has no fully
    restrained section and is a candidate for walking.
    """
    length_m = _check_positive("length_m", length_m)
    if len(end_tensions_N) != 2:
        raise ValueError("end_tensions_N must hold two values, one for each end")
    t1, t2 = end_tensions_N
    total_anchor = anchor_length(restrained_force_N, friction_N_m, t1) + anchor_length(
        restrained_force_N, friction_N_m, t2
    )
    _check_result("total anchor length", total_anchor, nonzero=False)
    return length_m < total_anchor


def _force_drop(restrained_force_N: float, post_buckle_force_N: float) -> float:
    restrained_force_N = _check_non_negative("restrained_force_N", restrained_force_N)
    post_buckle_force_N = _check_non_negative("post_buckle_force_N", post_buckle_force_N)
    if post_buckle_force_N > restrained_force_N:
        raise ValueError(
            "post_buckle_force_N must not exceed restrained_force_N: "
            f"|P_b| = {post_buckle_force_N!r} > |S_fr| = {restrained_force_N!r}"
        )
    return restrained_force_N - post_buckle_force_N


def virtual_anchor_spacing(
    restrained_force_N: float,
    post_buckle_force_N: float,
    friction_N_m: float,
) -> float:
    """Virtual anchor spacing [m] between two buckles of equal force ``P_b``.

    Each side of a buckle, friction rebuilds the compression from ``P_b`` to
    ``S_fr`` over the half-spacing ``(S_fr - P_b) / f_a`` (derived here).
    Two half-spacings lie between neighbouring buckles:

        VAS = 2 (|S_fr| - |P_b|) / f_a

    VAS goes to zero as ``P_b`` approaches ``S_fr``.  ``|P_b| > |S_fr|`` and
    zero or negative friction are refused.
    """
    friction = _check_positive("friction_N_m", friction_N_m)
    drop = _force_drop(restrained_force_N, post_buckle_force_N)
    return _check_result(
        "virtual_anchor_spacing", 2.0 * drop / friction, nonzero=drop > 0.0
    )


def feed_in_per_buckle(
    restrained_force_N: float,
    post_buckle_force_N: float,
    friction_N_m: float,
    e_modulus_pa: float,
    area_m2: float,
) -> float:
    """Axial expansion [m] fed into one buckle from both sides.

    Over a half-spacing ``L_h = (S_fr - P_b) / f_a`` the force relief falls
    linearly from ``S_fr - P_b`` at the buckle to zero at the virtual anchor.
    The pipe extends by the integral of the strain relief (derived here):

        one side  = integral (S_fr - S(x)) / (EA) dx = (S_fr - P_b)^2 / (2 f_a EA)
        per buckle = 2 * one side = (S_fr - P_b)^2 / (f_a EA)

    ``E`` and ``A`` are the steel modulus and wall cross-section area, as in
    :attr:`PipeSection.EA <digitalmodel.subsea.pipeline.global_buckling.PipeSection.EA>`.
    """
    friction = _check_positive("friction_N_m", friction_N_m)
    modulus = _check_positive("e_modulus_pa", e_modulus_pa)
    area = _check_positive("area_m2", area_m2)
    drop = _force_drop(restrained_force_N, post_buckle_force_N)
    feed_in = drop * drop / (friction * modulus * area)
    return _check_result("feed_in_per_buckle", feed_in, nonzero=drop > 0.0)

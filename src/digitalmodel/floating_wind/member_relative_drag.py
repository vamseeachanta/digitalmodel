# ABOUTME: Relative-velocity strip-theory drag on the vertical HydroDyn members (#7307).
# ABOUTME: Surge force and pitch moment with the surge-pitch coupling the diagonal damping drops.
"""Relative-velocity member drag of a floating hull, surge-pitch plane.

The OrcaFlex specs of the OC3-Hywind spar, ITI barge and MIT/NREL TLP write the
HydroDyn member drag as diagonal hull quadratic damping
(:func:`~digitalmodel.floating_wind.oc3_orcaflex_spec.member_quadratic_damping`).
That form acts on the hull velocity alone. It leaves out drag from current or
wave particle velocity, and the coupling between surge velocity and pitch rate.
This module evaluates the strip-theory drag with both included, for the same
members and coefficients, so the departure of the diagonal form can be stated
in numbers for a given motion and flow.

Method: the drag per unit length on each submerged vertical member is
``f(z) = 0.5 rho Cd D(z) |v_r(z)| v_r(z)``. The relative velocity is
``v_r(z) = U(z) - (u + q z)``: ``U(z)`` is the horizontal fluid velocity,
``u`` the hull surge velocity at the origin (still water level, on the hull
axis) and ``q`` the pitch rate about +y. The surge force is ``F = int f dz``
and the pitch moment about the origin is ``M = int z f dz``, the y-component
of ``r x f`` with ``r = (0, 0, z)``. This is the drag term of the Morison
form that the diagonal damping already cites: OpenFAST v4.1.0, Morison.f90
lines 3940 and 4300, with radius D/2. Hull motion is taken as small: the
members stay vertical and the wetted length is fixed at the still water line.

Integration is exact for the inputs accepted. ``D`` is linear along each member.
``U`` is uniform or piecewise linear, so ``v_r`` is linear on each
sub-interval. Each sub-interval is split where ``v_r`` changes sign. The
integrands are then polynomials of degree 4 at most. Three-point Gauss-Legendre
quadrature integrates polynomials up to degree 5 exactly.

Not represented here: sway and roll (the same form applies by symmetry for
members on the hull axis), heave (axial) drag, inertia and added-mass loads,
marine growth, members off the hull axis or inclined (refused), wave
stretching above still water, and change of the wetted length with motion.
The fluid velocity is a caller input; no wave or current kinematics are
derived here.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from typing import Any

from digitalmodel.floating_wind.oc3_orcaflex_spec import (
    _finite,
    member_quadratic_damping,
    vertical_member_segments,
)

METHOD = (
    "Strip-theory drag 0.5 rho Cd D |v_r| v_r on the vertical HydroDyn members "
    "below still water, v_r = U(z) - (u + q z); Morison drag term of OpenFAST "
    "v4.1.0 Morison.f90 lines 3940 and 4300. Small motion: members stay vertical, "
    "wetted length fixed at z = 0. Not represented: sway, roll, heave (axial) drag, "
    "inertia, marine growth, wave stretching."
)

# Three-point Gauss-Legendre nodes and weights on [-1, 1].
_GAUSS = ((-math.sqrt(0.6), 5.0 / 9.0), (0.0, 8.0 / 9.0), (math.sqrt(0.6), 5.0 / 9.0))


def _profile(fluid_velocity: Any) -> list[tuple[float, float]] | float:
    """A finite uniform velocity, or a validated piecewise-linear ``(z, U)`` list."""
    if isinstance(fluid_velocity, (int, float)) and not isinstance(fluid_velocity, bool):
        return _finite(fluid_velocity, "fluid_velocity")
    if not isinstance(fluid_velocity, Sequence) or isinstance(fluid_velocity, str):
        raise ValueError("fluid_velocity must be a number or a list of (z, U) pairs")
    points = []
    for item in fluid_velocity:
        if not isinstance(item, Sequence) or isinstance(item, str) or len(item) != 2:
            raise ValueError("each fluid_velocity point must be a (z, U) pair")
        points.append((_finite(item[0], "fluid_velocity z"), _finite(item[1], "fluid_velocity U")))
    if len(points) < 2:
        raise ValueError("a fluid_velocity profile needs at least two points")
    if any(b[0] <= a[0] for a, b in zip(points, points[1:])):
        raise ValueError("fluid_velocity z values must be strictly increasing")
    return points


def _fluid_at(profile: list[tuple[float, float]] | float, z: float) -> float:
    if isinstance(profile, float):
        return profile
    for (za, ua), (zb, ub) in zip(profile, profile[1:]):
        if za <= z <= zb:
            return ua + (ub - ua) * (z - za) / (zb - za)
    raise ValueError(f"fluid_velocity profile does not cover z = {z:g} m")


def _integrate_piece(k, z1, d1, z2, d2, profile, u, q, lo, hi):
    """``(int f dz, int z f dz)`` over ``[lo, hi]`` where ``v_r`` is linear."""
    def diameter(z):
        return d1 + (d2 - d1) * (z - z1) / (z2 - z1)

    def v_rel(z):
        return _fluid_at(profile, z) - (u + q * z)

    cuts = [lo, hi]
    va, vb = v_rel(lo), v_rel(hi)
    if va * vb < 0:
        cuts.insert(1, lo + (hi - lo) * va / (va - vb))
    force = moment = 0.0
    for a, b in zip(cuts, cuts[1:]):
        half, mid = 0.5 * (b - a), 0.5 * (a + b)
        for x, w in _GAUSS:
            z = mid + half * x
            v = v_rel(z)
            f = k * diameter(z) * abs(v) * v
            force += w * half * f
            moment += w * half * z * f
    return force, moment


def member_relative_drag_load(
    data: dict,
    water_density_te_m3: float,
    *,
    surge_velocity: float = 0.0,
    pitch_rate: float = 0.0,
    fluid_velocity: float | Sequence[tuple[float, float]] = 0.0,
    axial_drag: str = "refuse",
    marine_growth_depths: int | None = None,
) -> dict[str, Any]:
    """Surge force (kN) and pitch moment (kN.m) of the member drag with relative velocity.

    ``data`` is a ``generator_data.yml`` mapping with the HydroDyn member
    tables, read and checked as in
    :func:`~digitalmodel.floating_wind.oc3_orcaflex_spec.member_quadratic_damping`
    (same ``axial_drag`` and ``marine_growth_depths`` meaning). Water density is
    in te/m^3, ``surge_velocity`` in m/s, ``pitch_rate`` in rad/s about +y, so
    a positive rate moves points below still water towards -x.
    ``fluid_velocity`` is the horizontal fluid velocity along +x in m/s:
    a number for a uniform flow, or ``(z, U)`` pairs with z strictly
    increasing, interpolated linearly. The pairs must cover the wetted span of
    every member; extrapolation is refused.

    Returns the coupled ``surge_force_kN`` and ``pitch_moment_kNm``, and the
    diagonal-damping values for the same hull motion,
    ``-B11 u|u|`` and ``-B55 q|q|``. The diagonal values leave out the fluid
    velocity and the coupling. ``departure_kN`` and ``departure_kNm`` are
    coupled minus diagonal.
    """
    k, segments = vertical_member_segments(
        data, water_density_te_m3, axial_drag=axial_drag,
        marine_growth_depths=marine_growth_depths)
    u = _finite(surge_velocity, "surge_velocity")
    q = _finite(pitch_rate, "pitch_rate")
    profile = _profile(fluid_velocity)
    breaks = [] if isinstance(profile, float) else [z for z, _ in profile]
    force = moment = 0.0
    for z1, d1, z2, d2 in segments:
        if z2 < z1:
            z1, d1, z2, d2 = z2, d2, z1, d1
        top = min(z2, 0.0)
        if top <= z1:
            continue
        cuts = sorted({z1, top, *(z for z in breaks if z1 < z < top)})
        for lo, hi in zip(cuts, cuts[1:]):
            df, dm = _integrate_piece(k, z1, d1, z2, d2, profile, u, q, lo, hi)
            force += df
            moment += dm
    if not (math.isfinite(force) and math.isfinite(moment)):
        raise ValueError("member drag load overflow")
    b = member_quadratic_damping(
        data, water_density_te_m3, axial_drag=axial_drag,
        marine_growth_depths=marine_growth_depths)
    diag_force = -b[0] * abs(u) * u + 0.0  # + 0.0 turns -0.0 into 0.0
    diag_moment = -b[4] * abs(q) * q + 0.0
    return {
        "surge_force_kN": force,
        "pitch_moment_kNm": moment,
        "diagonal_surge_force_kN": diag_force,
        "diagonal_pitch_moment_kNm": diag_moment,
        "departure_kN": force - diag_force,
        "departure_kNm": moment - diag_moment,
        "inputs": {"surge_velocity_m_s": u, "pitch_rate_rad_s": q,
                   "fluid_velocity_m_s": profile if isinstance(profile, float)
                   else [list(p) for p in profile]},
        "method": METHOD,
        "comparator": "closed-form strip-theory limits (tests); no independent solver",
    }

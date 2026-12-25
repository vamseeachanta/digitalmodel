"""Keel guide of a spar in the TTR static screen (#7292).

A spar riser runs from the wellhead (``z = 0``) through the keel guide at
``z = z_k`` up to the tensioner at ``z = L``. The hull holds the riser at the
host offset ``X`` at the keel and keeps it vertical inside the hull, so the
free span is the lower span ``0 <= z <= z_k``:

* effective tension ``T(z) = T_base + w_s z`` over the full length, with the
  tension factor ``TF = T_top / (w_s L)`` on the full length and the keel
  tension ``T_k = T_top - w_s (L - z_k)``;
* the lower span is the pinned tensioned beam of
  :func:`digitalmodel.subsea.riser.ttr_screening.screen_ttr` with length
  ``z_k`` and top tension ``T_k`` (or a rotational spring at the wellhead);
* the keel joint angle is the slope ``y'(z_k)`` of the lower span against the
  vertical riser in the hull;
* the keel contact force is the lateral force the guide carries,
  ``H = T_k y'(z_k) - EI y'''(z_k)`` (positive towards the offset), from the
  same finite-difference solution with Richardson extrapolation (spacing h
  and h/2). At constant tension it reduces to ``H = T X / z_k - w z_k / 2``.

The keel guide is a rigid pinned support: hull pitch, guide clearance, friction,
the keel-joint taper and its moment are not modelled. SI units; this module
holds no engineering default.
"""
from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

from digitalmodel.drilling_riser.riser_response import (
    _FD_MAX_INTERVALS,
    _FD_MIN_INTERVALS,
    TENSION_CONSTANT,
    _fd_solve,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.drilling_riser.riser_response_base_spring import _fd_solve_base_spring
from digitalmodel.subsea.riser.ttr_screening import (
    TTRScreenResult,
    screen_ttr,
    submerged_weight_n_per_m,
)

#: Gaps of the keel-guide screen; replaces "Keel-joint contact is not established".
KEEL_NOT_ESTABLISHED = (
    "The keel guide is a rigid pinned lateral support at the host offset: hull pitch, "
    "guide clearance and friction, the keel-joint taper and its moment are not established.",
    "Above the keel the riser carries the same submerged weight per metre and no current load; "
    "buoyancy cans and guides inside the hull are not modelled.",
    "The geometric stroke is that of the lower span to the keel; stroke from hull pitch is not established.",
)


@dataclass(frozen=True)
class TTRKeelGuideResult:
    """Keel-guide screen result (SI units)."""

    #: Screen of the lower span, wellhead to keel guide.
    span: TTRScreenResult
    length_m: float
    keel_elevation_m: float
    top_tension_n: float
    #: Top tension over the submerged weight of the full length.
    tension_factor: float
    keel_tension_n: float
    #: Slope of the lower span at the keel guide [rad], signed.
    keel_angle_rad: float
    #: Lateral force carried by the keel guide [N], positive towards the offset.
    keel_contact_force_n: float
    not_established: tuple[str, ...]

    @property
    def keel_angle_deg(self) -> float:
        return math.degrees(self.keel_angle_rad)

    @property
    def tension_factor_within_criterion(self) -> bool:
        return within_limit(self.span.minimum_tension_factor, self.tension_factor)


def _keel_force(zk, X, tb, tk, ei, w, k_theta):
    """``T_k y'(z_k) - EI y'''(z_k)`` by finite differences, Richardson-extrapolated."""
    q = (tk - tb) / zk
    n = int(min(max(math.ceil(5.0 * math.sqrt(tk / ei) * zk), _FD_MIN_INTERVALS), _FD_MAX_INTERVALS))

    def top_force(m):
        h = zk / m
        if k_theta is None:
            _, y, u, _, upper, _ = _fd_solve(zk, X, tb, q, ei, w, m)
        else:
            _, y, u, _, upper, _, _ = _fd_solve_base_spring(zk, X, tb, q, ei, w, m, k_theta)
        du = (3.0 * u[-1] - 4.0 * u[-2] + u[-3]) / (2.0 * h)
        return tk * upper - ei * du

    return (4.0 * top_force(2 * n) - top_force(n)) / 3.0


def screen_ttr_keel_guide(
    *,
    length_m: float,
    keel_elevation_m: float,
    outer_diameter_m: float,
    wall_thickness_m: float,
    inner_strings: Sequence[tuple[float, float]],
    steel_density_kg_m3: float,
    youngs_modulus_pa: float,
    contents_density_kg_m3: float,
    seawater_density_kg_m3: float,
    top_offset_m: float,
    current_load_n_per_m: float,
    minimum_tension_factor: float,
    stroke_capacity_m: float,
    top_tension_n: float | None = None,
    tension_factor: float | None = None,
    n_nodes: int = 201,
    base_rotational_stiffness_nm_per_rad: float | None = None,
) -> TTRKeelGuideResult:
    """Screen a spar TTR with a keel guide at ``keel_elevation_m`` above the wellhead.

    ``length_m`` runs from the wellhead to the tensioner; give exactly one of
    ``top_tension_n`` (at the tensioner) or ``tension_factor`` (on the full
    length). Other inputs are those of :func:`screen_ttr`.
    """
    if (top_tension_n is None) == (tension_factor is None):
        raise ValueError("give exactly one of top_tension_n or tension_factor")
    L, zk = float(length_m), float(keel_elevation_m)
    if not (math.isfinite(L) and L > 0):
        raise ValueError(f"length_m must be positive, got {length_m!r}")
    if not (math.isfinite(zk) and 0.0 < zk <= L):
        raise ValueError(f"keel_elevation_m must be in (0, length_m = {L}], got {keel_elevation_m!r}")
    w_s = submerged_weight_n_per_m(
        outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
        inner_strings=inner_strings, steel_density_kg_m3=steel_density_kg_m3,
        contents_density_kg_m3=contents_density_kg_m3,
        seawater_density_kg_m3=seawater_density_kg_m3)
    if w_s <= 0:
        raise ValueError(f"submerged weight {w_s:.3f} N/m is not positive; tension factor undefined")
    t_top = float(top_tension_n) if top_tension_n is not None else float(tension_factor) * w_s * L
    t_keel = t_top - w_s * (L - zk)
    span = screen_ttr(
        length_m=zk, outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
        inner_strings=inner_strings, steel_density_kg_m3=steel_density_kg_m3,
        youngs_modulus_pa=youngs_modulus_pa, contents_density_kg_m3=contents_density_kg_m3,
        seawater_density_kg_m3=seawater_density_kg_m3, top_offset_m=top_offset_m,
        current_load_n_per_m=current_load_n_per_m, minimum_tension_factor=minimum_tension_factor,
        stroke_capacity_m=stroke_capacity_m, top_tension_n=t_keel, n_nodes=n_nodes,
        base_rotational_stiffness_nm_per_rad=base_rotational_stiffness_nm_per_rad)
    bore = outer_diameter_m - 2.0 * wall_thickness_m
    ei = youngs_modulus_pa * math.pi / 64.0 * (outer_diameter_m**4 - bore**4)
    X, w = float(top_offset_m), float(current_load_n_per_m)
    if span.response.tension_model == TENSION_CONSTANT:
        t_mean = 0.5 * (t_keel + span.base_tension_n)
        force = t_mean * X / zk - w * zk / 2.0
    else:
        k = None if base_rotational_stiffness_nm_per_rad is None else float(base_rotational_stiffness_nm_per_rad)
        force = _keel_force(zk, X, span.base_tension_n, t_keel, ei, w, k)
    gaps = tuple(s for s in span.not_established if not s.startswith("Keel-joint contact")) + KEEL_NOT_ESTABLISHED
    return TTRKeelGuideResult(
        span=span,
        length_m=L,
        keel_elevation_m=zk,
        top_tension_n=t_top,
        tension_factor=t_top / (w_s * L),
        keel_tension_n=t_keel,
        keel_angle_rad=span.response.angle_upper_rad,
        keel_contact_force_n=float(force),
        not_established=gaps,
    )

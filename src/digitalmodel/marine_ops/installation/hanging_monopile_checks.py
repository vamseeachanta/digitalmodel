# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Checks on the hanging-monopile model that do not use its matrices.

Three independent routes:

* a finite element beam model of the pile and legs, which shares only the input data;
* hand formulas for the jack-up alone and for the pile swinging in a rigid gripper;
* a published period curve for a pile in a jack-up gripper, and the published
  coupled jack-up mode.

Sources and results are in ``docs/domains/installation/hanging-monopile-lowering.md``.
"""

from __future__ import annotations

import math
from dataclasses import replace

import numpy as np
from scipy.linalg import eigh
from scipy.optimize import brentq

from digitalmodel.marine_ops.installation.hanging_monopile import (
    GRAVITY,
    Crane,
    JackUp,
    Pile,
    Site,
    System,
    jackup_properties,
    leg_length,
    natural_modes,
    position,
)

PUBLISHED_SOURCE = "https://resolver.tudelft.nl/uuid:83620b89-29d7-4548-b72b-7ab7031e7ed1"
# Burghgraef (2024), Figure 29, "AM with Morison" markers, read from the plot to about 0.05 s.
PUBLISHED_SWING_S = {
    0.0: 8.40, 5.0: 8.40, 10.0: 8.55, 15.0: 8.95, 20.0: 9.65, 25.0: 10.70,
    30.0: 12.10, 35.0: 13.85, 40.0: 15.90, 45.0: 18.25, 50.0: 20.85,
}
# Same source, Figure 25 (surge-led mode), 8 s motion period curve, read to about 0.02 s.
PUBLISHED_JACKUP_MODE_S = {0.0: 6.39, 10.0: 6.90, 20.0: 7.39, 30.0: 7.17, 40.0: 6.98, 50.0: 6.85}


def _hermite(x: float, length: float) -> tuple[np.ndarray, np.ndarray]:
    """Cubic beam shape functions and their slopes at x from the first node."""
    r = x / length
    shape = np.array([1 - 3 * r**2 + 2 * r**3, length * (r - 2 * r**2 + r**3),
                      3 * r**2 - 2 * r**3, length * (r**3 - r**2)])
    slope = np.array([(6 * r**2 - 6 * r) / length, 1 - 4 * r + 3 * r**2,
                      (6 * r - 6 * r**2) / length, 3 * r**2 - 2 * r])
    return shape, slope


def _mesh(breaks: list[float], target: float) -> np.ndarray:
    points = sorted(set(breaks))
    nodes = [points[0]]
    for start, end in zip(points, points[1:]):
        count = max(1, math.ceil((end - start) / target))
        nodes.extend(start + (end - start) * (i + 1) / count for i in range(count))
    return np.array(nodes)


def _beam(nodes, bending, mass, spring, tension) -> tuple[np.ndarray, np.ndarray]:
    """Euler-Bernoulli beam. ``mass``, ``spring`` and ``tension`` are functions of position."""
    size = 2 * len(nodes)
    k, m = np.zeros((size, size)), np.zeros((size, size))
    points, weights = np.polynomial.legendre.leggauss(5)
    for i, (start, end) in enumerate(zip(nodes, nodes[1:])):
        h = end - start
        index = np.ix_(range(2 * i, 2 * i + 4), range(2 * i, 2 * i + 4))
        k[index] += bending / h**3 * np.array([
            [12, 6 * h, -12, 6 * h], [6 * h, 4 * h * h, -6 * h, 2 * h * h],
            [-12, -6 * h, 12, -6 * h], [6 * h, 2 * h * h, -6 * h, 4 * h * h]])
        for point, weight in zip(points, weights):
            x = h * (point + 1) / 2
            shape, slope = _hermite(x, h)
            k[index] += weight * h / 2 * (spring(start + x) * np.outer(shape, shape)
                                          + tension(start + x) * np.outer(slope, slope))
            m[index] += weight * h / 2 * mass(start + x) * np.outer(shape, shape)
    return k, m


def beam_periods(system: System, tip_depth_m: float, *, element_m: float = 2.5,
                 pile_bending_factor: float = 1.0, count: int = 3) -> np.ndarray:
    """Longest natural periods of a beam model of the pile, the legs and the hull.

    The pile is a flexible beam with the axial force that its weight, buoyancy, hook
    load and shaft friction produce. The legs are beams under the hull weight. A
    ``pile_bending_factor`` above one stiffens the pile, which separates the effect of its
    flexibility from any error in the three-freedom model.
    """
    pile, crane, jackup, site = system.pile, system.crane, system.jackup, system.site
    place = position(system, tip_depth_m)
    depth, buried = place.tip_depth_m, place.penetration_m
    density = site.water_density_kg_m3

    water = density * (system.added_mass_coefficient * pile.outer_area_m2 + pile.inner_area_m2)
    weight = pile.mass_per_length_kg_m * GRAVITY
    uplift = density * GRAVITY * pile.steel_area_m2

    def pile_mass(s: float) -> float:
        return pile.mass_per_length_kg_m + (water if buried < s < depth else 0.0)

    def pile_spring(s: float) -> float:
        z = buried - s
        return site.soil_stiffness_N_m2 + site.soil_stiffness_gradient_N_m3 * z if z > 0 else 0.0

    def pile_tension(s: float) -> float:
        friction = place.soil_load_N * ((buried - s) / buried) ** 2 if s < buried else 0.0
        return place.hook_load_N - weight * (pile.length_m - s) + uplift * max(depth - s, 0.0) + friction

    nodes = _mesh([0.0, buried, depth, place.gripper_m, pile.length_m], element_m)
    k_pile, m_pile = _beam(nodes, pile.bending_stiffness_Nm2 * pile_bending_factor,
                           pile_mass, pile_spring, pile_tension)

    length, legs = leg_length(system), jackup.leg_count
    bottom, top = jackup.spudcan_depth_m, jackup.spudcan_depth_m + site.water_depth_m
    added = ((jackup.leg_inertia_coefficient - 1.0) * density * math.pi
             * jackup.leg_hydrodynamic_diameter_m**2 / 4.0)
    leg_nodes = _mesh([0.0, bottom, top, length], element_m)
    k_leg, m_leg = _beam(
        leg_nodes, legs * jackup.leg_bending_stiffness_Nm2,
        lambda s: legs * (jackup.leg_mass_per_length_kg_m + (added if bottom < s < top else 0.0)),
        lambda s: 0.0, lambda s: -jackup.hull_mass_kg * GRAVITY)
    k_leg[1, 1] += legs * jackup.spudcan_rotational_stiffness_Nm_rad
    hull = len(k_leg) - 2
    m_leg[hull, hull] += jackup.hull_mass_kg

    offset = len(k_pile)
    size = offset + len(k_leg)
    stiffness, mass = np.zeros((size, size)), np.zeros((size, size))
    stiffness[:offset, :offset], mass[:offset, :offset] = k_pile, m_pile
    stiffness[offset:, offset:], mass[offset:, offset:] = k_leg, m_leg
    grip = 2 * int(np.argmin(np.abs(nodes - place.gripper_m)))
    for node, spring in ((grip, crane.gripper_stiffness_N_m),
                         (offset - 2, place.hook_load_N / place.wire_length_m)):
        index = np.ix_((node, offset + hull), (node, offset + hull))
        stiffness[index] += spring * np.array([[1.0, -1.0], [-1.0, 1.0]])
    # No displacement at the spudcan and no rotation at the hull.
    keep = np.setdiff1d(np.arange(size), [offset, size - 1])
    values = eigh(stiffness[np.ix_(keep, keep)], mass[np.ix_(keep, keep)],
                  eigvals_only=True, subset_by_index=[0, count - 1])
    if values[0] <= 0.0:
        raise ValueError("the pile is statically unstable at this position")
    return 2.0 * math.pi / np.sqrt(values)


def swing_period_hand(pile: Pile, crane: Crane, draft_m: float, *, density_kg_m3: float = 1025.0,
                      buoyancy: bool = True, added_mass_coefficient: float = 1.0) -> float:
    """Hand formula: a hanging pile turning about a rigid gripper on a still hull.

    Without buoyancy this is the published stiffness ``W (a + a^2/c - a^2/2L + b^2/2L)``,
    with ``a`` and ``b`` the pile lengths above and below the gripper, ``c`` the wire
    length and ``L`` the pile length. The inertia is that of a uniform rod plus the external
    added mass and the water inside.
    """
    if not (math.isfinite(draft_m) and draft_m >= 0.0):
        raise ValueError(f"draft_m must be finite and >= 0, got {draft_m}")
    length, below = pile.length_m, draft_m + crane.gripper_elevation_m
    above = length - below
    wire = crane.tip_elevation_m - (length - draft_m)
    weight = pile.mass_kg * GRAVITY
    uplift = density_kg_m3 * GRAVITY * pile.steel_area_m2 * draft_m if buoyancy else 0.0
    hook = weight - uplift
    stiffness = (hook * (above + above**2 / wire) - weight * (above**2 - below**2) / (2.0 * length)
                 - uplift * (below - draft_m / 2.0))
    water = density_kg_m3 * (added_mass_coefficient * pile.outer_area_m2 + pile.inner_area_m2)
    near = crane.gripper_elevation_m
    inertia = (pile.mass_kg * (length**2 / 12.0 + (length / 2.0 - below) ** 2)
               + water * (below**3 - near**3) / 3.0)
    return 2.0 * math.pi * math.sqrt(inertia / stiffness)


def jackup_period_hand(system: System) -> float:
    """Hand formula for the bare jack-up: leg stiffness, P-delta as 1.2 W/L, 0.4 of the leg mass."""
    jackup, length = system.jackup, leg_length(system)
    ratio = jackup.spudcan_rotational_stiffness_Nm_rad * length / jackup.leg_bending_stiffness_Nm2
    stiffness = (jackup.leg_count * 12.0 * jackup.leg_bending_stiffness_Nm2 / length**3
                 * (1.0 + ratio) / (4.0 + ratio) - 1.2 * jackup.hull_mass_kg * GRAVITY / length)
    added = ((jackup.leg_inertia_coefficient - 1.0) * system.site.water_density_kg_m3
             * math.pi * jackup.leg_hydrodynamic_diameter_m**2 / 4.0 * system.site.water_depth_m)
    legs = jackup.leg_count * (jackup.leg_mass_per_length_kg_m * length + added)
    return 2.0 * math.pi * math.sqrt((jackup.hull_mass_kg + 0.4 * legs) / stiffness)


def published_pile() -> tuple[Pile, Crane]:
    """Pile and crane of the published case. Steel buoyancy is left out, as in the source."""
    return (Pile(3.2e6, 115.0, 12.0, steel_density_kg_m3=7.85e6),
            Crane(tip_elevation_m=210.0, gripper_elevation_m=16.0, gripper_stiffness_N_m=3.0e7))


def published_system(gripper_stiffness_N_m: float = 3.0e7) -> System:
    """The published case with a jack-up that has its static stiffness and surge period.

    The source gives 1.917 m of sway under 100 MN, and a 6.45 s surge period without the
    pile. It does not give the gripper stiffness; 3e7 N/m is the value of Li et al. (2016).
    """
    pile, crane = published_pile()
    crane = Crane(crane.tip_elevation_m, crane.gripper_elevation_m, gripper_stiffness_N_m)
    stiffness = 100.0e6 / 1.917
    hull = stiffness * (6.45 / (2.0 * math.pi)) ** 2

    def build(bending: float) -> System:
        return System(pile, crane, JackUp(hull, 4, 10.0, 0.0, bending, 0.0, 0.0, 1.0, 1.0, (0.0,) * 4),
                      Site(50.0, 1.0e7, 1.0e7, 10.0))

    geometric = 1.2 * hull * GRAVITY / 60.0
    bending = brentq(lambda value: jackup_properties(build(value))["stiffness_N_m"] - stiffness,
                     (stiffness + 0.5 * geometric) * 60.0**3 / 12.0, 1.0e14)
    return build(bending)


def run_checks(system: System, tip_depths_m: list[float]) -> list[dict]:
    """Compare the model with every independent route. Each row has its own limit."""
    rows: list[dict] = []

    def add(check: str, depth: float | None, model: float, reference: float, limit: float) -> None:
        error = abs(model / reference - 1.0)
        rows.append({"check": check, "tip_depth_m": depth, "model_s": float(model),
                     "reference_s": float(reference), "difference": float(model / reference - 1.0),
                     "limit": limit, "passed": bool(error <= limit)})

    for depth in tip_depths_m:
        modes = natural_modes(system, depth)
        # 30 times stiffer is near enough rigid; far more than that loses digits to round-off.
        stiffened = beam_periods(system, depth, element_m=5.0, pile_bending_factor=30.0)
        flexible = beam_periods(system, depth)
        # Pile bending matters once the pile is held over more than two diameters of soil.
        limit = 0.02 if modes.place.penetration_m <= 2.0 * system.pile.diameter_m else 0.20
        for i in range(2):
            add(f"beam model, stiffened pile, mode {i + 1}", depth, modes.coupled_s[i], stiffened[i], 0.01)
            add(f"beam model, real pile, mode {i + 1}", depth, modes.coupled_s[i], flexible[i], limit)
    modes = natural_modes(system, tip_depths_m[0])
    add("hand formula, jack-up alone", None, modes.jackup_alone_s, jackup_period_hand(system), 0.02)
    stiff = replace(system, crane=replace(system.crane, gripper_stiffness_N_m=1.0e12))
    for draft in (0.0, system.site.water_depth_m / 2.0, system.site.water_depth_m):
        add("hand formula, pile in a rigid gripper", draft, natural_modes(stiff, draft).pile_alone_s[0],
            swing_period_hand(system.pile, system.crane, draft,
                              density_kg_m3=system.site.water_density_kg_m3,
                              added_mass_coefficient=system.added_mass_coefficient), 0.01)
    published = published_system(1.0e12)
    for draft, period in PUBLISHED_SWING_S.items():
        add("published curve, pile in a rigid gripper", draft,
            natural_modes(published, draft).pile_alone_s[0], period, 0.02)
    coupled = published_system()
    for draft, period in PUBLISHED_JACKUP_MODE_S.items():
        modes = natural_modes(coupled, draft)
        add("published curve, coupled jack-up mode", draft, modes.coupled_s[modes.jackup_mode], period, 0.10)
    return rows

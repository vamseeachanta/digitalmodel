# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Static buoyancy-can uplift and vertical tension chain of a free-standing riser.

First slice of the free-standing (hybrid tower / single-line offset) riser
screen. Two closed-form steps, consistent SI units (N, m, kg, s):

1. Buoyancy-can net uplift (Archimedes' principle, OpenStax University
   Physics Volume 1, 2016, section 14.4)::

       U = g * (rho_sw * V_ext - m_dry - rho_sw * sum(V_flooded))

   ``V_ext`` is the external displaced volume of the can and stays fixed when
   compartments flood. Each flooded compartment adds the seawater mass held in
   its internal volume; that ballast is counted once, in the last term. The
   flooded volumes are explicit inputs, so compartments need not be equal.
   A negative ``U`` is reported as computed: the can is then net heavy.

2. Vertical effective-tension chain (translational equilibrium, OpenStax
   University Physics Volume 1, 2016, section 12.1, equations 12.2 and 12.3),
   sections listed from the can down to the base, upward force positive::

       T_top   = U + F_z,jumper
       T_lower = T_upper - w_i * L_i          (per section i)
       TF_base = T_base / W_sub,   W_sub = sum(w_i * L_i)

   ``F_z,jumper`` is the vertical force the jumper applies to the can,
   upward positive (a hanging jumper pulls down, so it is usually negative).
   ``w_i`` is the submerged weight per unit length of section i.

A base tension at or below zero is returned as computed with
``base_tension_positive`` false; the tower is then not in the tensioned state
this chain assumes and the minimum tension-factor criterion is not met.

Not covered by this slice: tower inclination under jumper horizontal load
and current, the jumper catenary and its bend radius, the bundle variant, the
can-diameter sensitivity, and the worked configurations. Dynamic response,
VIV of the tower, can-tether fatigue and installation are not established by
this static screen.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import fsum, isfinite
from numbers import Real
from typing import Iterable


def _real(value: object, label: str) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{label} must be a finite real number")
    result = float(value)
    if not isfinite(result):
        raise ValueError(f"{label} must be a finite real number")
    return result


def _positive(value: object, label: str) -> float:
    result = _real(value, label)
    if result <= 0.0:
        raise ValueError(f"{label} must be positive")
    return result


def _non_negative(value: object, label: str) -> float:
    result = _real(value, label)
    if result < 0.0:
        raise ValueError(f"{label} must not be negative")
    return result


@dataclass(frozen=True)
class BuoyancyCanUplift:
    """Forces on the buoyancy can in N; upward positive for ``net_uplift_n``."""

    displaced_weight_n: float
    dry_weight_n: float
    flooded_ballast_weight_n: float
    net_uplift_n: float


def buoyancy_can_net_uplift(
    *,
    external_volume_m3: float,
    dry_mass_kg: float,
    seawater_density_kg_m3: float,
    gravity_m_s2: float,
    flooded_compartment_volumes_m3: Iterable[float] = (),
) -> BuoyancyCanUplift:
    """Return the can net uplift for an intact or flooded-compartment state.

    ``flooded_compartment_volumes_m3`` lists the internal volume of each
    flooded compartment; an empty sequence is the intact case. The flooded
    total must not exceed the external volume.
    """
    v_ext = _positive(external_volume_m3, "external_volume_m3")
    m_dry = _non_negative(dry_mass_kg, "dry_mass_kg")
    rho = _positive(seawater_density_kg_m3, "seawater_density_kg_m3")
    g = _positive(gravity_m_s2, "gravity_m_s2")
    flooded = [
        _non_negative(v, "flooded_compartment_volumes_m3")
        for v in flooded_compartment_volumes_m3
    ]
    v_flooded = fsum(flooded)
    if v_flooded > v_ext:
        raise ValueError("flooded compartment volumes exceed the external volume")
    displaced = rho * g * v_ext
    dry = m_dry * g
    ballast = rho * g * v_flooded
    return BuoyancyCanUplift(
        displaced_weight_n=displaced,
        dry_weight_n=dry,
        flooded_ballast_weight_n=ballast,
        net_uplift_n=fsum((displaced, -dry, -ballast)),
    )


@dataclass(frozen=True)
class TowerSection:
    """Vertical tower section: length in m, submerged weight in N/m."""

    length_m: float
    submerged_weight_n_per_m: float


@dataclass(frozen=True)
class TensionChain:
    """Effective tensions in N from the can (top) to the base.

    ``section_tensions_n`` holds one ``(upper, lower)`` pair per section in
    input order. The criterion is ``base_tension_n > 0`` and
    ``base_tension_factor >= minimum_base_tension_factor``.
    """

    top_tension_n: float
    section_tensions_n: tuple[tuple[float, float], ...]
    base_tension_n: float
    total_submerged_weight_n: float
    base_tension_factor: float
    base_tension_positive: bool
    minimum_base_tension_factor: float
    tension_factor_criterion_met: bool


def vertical_tension_chain(
    *,
    can_net_uplift_n: float,
    jumper_vertical_force_n: float,
    sections: Iterable[TowerSection],
    minimum_base_tension_factor: float,
) -> TensionChain:
    """Return the vertical effective-tension chain and the base criterion.

    ``sections`` run from the can down to the base. The total submerged tower
    weight must be positive so the base tension factor is defined.
    ``minimum_base_tension_factor`` is a supplied limit (no clause value is
    held by this repository).
    """
    uplift = _real(can_net_uplift_n, "can_net_uplift_n")
    jumper_fz = _real(jumper_vertical_force_n, "jumper_vertical_force_n")
    tf_min = _non_negative(minimum_base_tension_factor, "minimum_base_tension_factor")
    rows = tuple(sections)
    if not rows:
        raise ValueError("sections must contain at least one TowerSection")
    weights = []
    for row in rows:
        if not isinstance(row, TowerSection):
            raise ValueError("sections must contain TowerSection items")
        length = _positive(row.length_m, "length_m")
        w = _real(row.submerged_weight_n_per_m, "submerged_weight_n_per_m")
        weights.append(w * length)
    total = fsum(weights)
    if total <= 0.0:
        raise ValueError("total submerged tower weight must be positive")

    top = fsum((uplift, jumper_fz))
    pairs = []
    for i in range(len(weights)):
        upper = fsum([top, *(-x for x in weights[:i])])
        lower = fsum([top, *(-x for x in weights[: i + 1])])
        pairs.append((upper, lower))
    base = pairs[-1][1]
    factor = base / total
    positive = base > 0.0
    return TensionChain(
        top_tension_n=top,
        section_tensions_n=tuple(pairs),
        base_tension_n=base,
        total_submerged_weight_n=total,
        base_tension_factor=factor,
        base_tension_positive=positive,
        minimum_base_tension_factor=tf_min,
        tension_factor_criterion_met=positive and factor >= tf_min,
    )

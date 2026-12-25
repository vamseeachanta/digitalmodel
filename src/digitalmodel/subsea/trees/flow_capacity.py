# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Bore-area capacity screen and separate production/annulus port handoff.

API RP 14E is the intended erosional-screen reference and API 17D / API 6A
identify the equipment scope. Verified editions and clause locators are not
available here; no standard compliance or rating qualification is asserted.
No standard coefficient is included. The caller supplies a coefficient in SI
units, C [m/s * sqrt(kg/m3)], for v_limit=C/sqrt(rho); Q_limit=pi*d^2*v_limit/4.
An oilfield-unit C value cannot be passed unchanged. Selection of C requires
an independently qualified design basis. This velocity-only screen excludes
sand erosion, corrosion, multiphase slip and pressure-loss prediction.

The handoff carries the supplied operating rates and pressure, flags the rate
criterion, and never silently clips flow. Production and annulus remain
separate streams. Downstream network composition remains outside this module.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, positive


@dataclass(frozen=True)
class BoreCapacity:
    """Velocity ceiling in m/s and volumetric rate ceiling in m3/s."""

    velocity_m_s: float
    rate_m3_s: float

    def __post_init__(self) -> None:
        """Require finite positive real ceilings even for directly built results."""
        object.__setattr__(self, "velocity_m_s", positive("velocity_m_s", self.velocity_m_s))
        object.__setattr__(self, "rate_m3_s", positive("rate_m3_s", self.rate_m3_s))


def bore_capacity(diameter_m: float, density_kg_m3: float,
                  erosional_coefficient_si: float) -> BoreCapacity:
    """Calculate one port ceiling using the explicit, caller-qualified C.

    Domain: each input is a finite, positive real scalar (Python or NumPy
    integer or float). Booleans, None, complex, text, dates and masked values
    raise TypeError; NaN, infinities, zero and negatives raise ValueError.
    """
    diameter_m = positive("diameter_m", diameter_m)
    density_kg_m3 = positive("density_kg_m3", density_kg_m3)
    erosional_coefficient_si = positive("erosional_coefficient_si", erosional_coefficient_si)
    velocity = erosional_coefficient_si / math.sqrt(density_kg_m3)
    return BoreCapacity(velocity, math.pi * diameter_m**2 * velocity / 4)


@dataclass(frozen=True)
class FlowHandoff:
    """Separate port rates, downstream pressure and velocity-screen outcome."""

    production_rate_m3_s: float
    annulus_rate_m3_s: float
    downstream_pressure_pa: float
    within_capacity: bool


def flow_handoff(production_rate_m3_s: float, annulus_rate_m3_s: float,
                 production_capacity: BoreCapacity, annulus_capacity: BoreCapacity | None,
                 upstream_pressure_pa: float, pressure_drop_pa: float) -> FlowHandoff:
    """Carry actual rates without mixing ports; losses are caller-supplied.

    Domain: rates and pressures are finite, nonnegative real scalars; the
    production capacity is a ``BoreCapacity`` and the annulus capacity a
    ``BoreCapacity`` or None. Other types raise TypeError.
    """
    production_rate_m3_s = non_negative("production_rate_m3_s", production_rate_m3_s)
    annulus_rate_m3_s = non_negative("annulus_rate_m3_s", annulus_rate_m3_s)
    upstream_pressure_pa = non_negative("upstream_pressure_pa", upstream_pressure_pa)
    pressure_drop_pa = non_negative("pressure_drop_pa", pressure_drop_pa)
    if not isinstance(production_capacity, BoreCapacity):
        raise TypeError("production_capacity must be a BoreCapacity")
    if annulus_capacity is not None and not isinstance(annulus_capacity, BoreCapacity):
        raise TypeError("annulus_capacity must be a BoreCapacity or None")
    if pressure_drop_pa > upstream_pressure_pa:
        raise ValueError("pressure drop exceeds available pressure")
    if annulus_capacity is None and annulus_rate_m3_s:
        raise ValueError("annulus flow requires an annulus capacity")
    annulus_limit = annulus_capacity.rate_m3_s if annulus_capacity else 0.0
    within = (within_limit(production_rate_m3_s, production_capacity.rate_m3_s)
              and within_limit(annulus_rate_m3_s, annulus_limit))
    return FlowHandoff(production_rate_m3_s, annulus_rate_m3_s,
                       upstream_pressure_pa - pressure_drop_pa, within)

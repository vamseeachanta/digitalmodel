# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Elastic demand/capacity screens for the circular-tube frame (lbf, in, psi)."""

import math
from dataclasses import asdict, dataclass

from digitalmodel.common.limits import within_limit

from .member_check import (
    pin_shear_check,
    tube_stress,
    unity_ratio,
    von_mises_tube,
    weld_throat_check,
)


def require_positive(**inputs):
    for name, value in inputs.items():
        if isinstance(value, bool) or not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive")


def _check(demand, limit):
    require_positive(allowable_psi=limit)
    if not math.isfinite(demand):
        raise ValueError("Non-finite stress demand")
    unity = unity_ratio(float(demand), limit)
    return dict(
        demand_psi=float(demand), allowable_psi=limit, unity=unity, passes=within_limit(unity, 1)
    )


def tube_end(actions, section, fy_psi, intensity_allowable_psi):
    """Envelope the absolute stress components at one end, including torsion.

    ASME-style stress intensity is the principal stress range. With a single
    normal stress and shear, the third principal stress (zero) lies between
    the other two. The comparison limit is a supplied project assumption.
    """
    n, vy, vz, torque, my, mz = actions
    area, inertia, od = section["A"], section["I"], section["OD"]
    require_positive(area=area, inertia=inertia, od=od)
    stress = tube_stress(
        abs(n), math.hypot(vy, vz), math.hypot(my, mz), area, inertia, od
    )
    tau = stress["shear_avg"] + abs(torque) * od / (4 * inertia)
    vm = von_mises_tube(stress["axial"], stress["bending"], tau)
    intensity = math.hypot(stress["axial"] + stress["bending"], 2 * tau)
    return {
        "von_mises_yield": _check(vm, fy_psi),
        "von_mises_asd": _check(vm, 0.6 * fy_psi),
        "asme_intensity": _check(intensity, intensity_allowable_psi),
    }


@dataclass(frozen=True)
class Hardware:
    """Trial geometry and project stress limits, all replaceable assumptions.

    Basis of weld_throat_in: equal-leg fillet, throat = leg / sqrt(2) with a
    0.120 in leg. The rounded 0.707 gave a throat 0.0151 % smaller; it was
    replaced by the exact factor (PRO-139, #5467).
    """

    bolt_diameter_in: float = 8 / 25.4
    bolt_area_in2: float = 36.6 / 25.4**2
    bolt_allowable_psi: float = 72_200
    bolt_pitch_in: float = 2.0
    bolt_row_spacing_in: float = 2.0
    plate_thickness_in: float = 0.250
    bearing_allowable_psi: float = 37_800
    pin_diameter_in: float = 0.5
    pin_span_in: float = 2.0
    c1_spacing_in: float = 2.0
    pin_shear_allowable_psi: float = 54_000
    pin_bending_allowable_psi: float = 72_000
    weld_throat_in: float = 0.120 / math.sqrt(2.0)
    weld_allowable_psi: float = 21_000

    def __post_init__(self):
        require_positive(**asdict(self))
        if min(self.bolt_pitch_in, self.bolt_row_spacing_in) < self.bolt_diameter_in:
            raise ValueError("bolt pitch and row spacing must accommodate the shank diameter")
        if self.bolt_area_in2 > math.pi * self.bolt_diameter_in**2 / 4:
            raise ValueError("Effective bolt area exceeds shank area")


def bolt_group(reaction, spec: Hardware):
    """Six equal bolts on a centred rectangular grid in local plate XY.

    Elastic distribution for a rigid plate. Count the magnitude of normal
    load even on the compression side, without taking credit for contact.
    """
    fx, fy, fz, mx, my, mz = reaction
    a, b = spec.bolt_pitch_in, spec.bolt_row_spacing_in / 2
    sum_x2, sum_y2 = 4 * a**2, 6 * b**2
    twist = mz / (sum_x2 + sum_y2)
    combined, bearing = [], []
    for x in (-a, 0, a):
        for y in (-b, b):
            normal = fz / 6 + mx * y / sum_y2 - my * x / sum_x2
            shear = math.hypot(fx / 6 - twist * y, fy / 6 + twist * x)
            combined.append(von_mises_tube(normal, 0, shear) / spec.bolt_area_in2)
            bearing.append(shear / (spec.bolt_diameter_in * spec.plate_thickness_in))
    return {
        "bolt_combined": _check(max(combined), spec.bolt_allowable_psi),
        "plate_bearing": _check(max(bearing), spec.bearing_allowable_psi),
    }


def clevis(force, spec: Hardware):
    """Simply supported cross pin under a central transverse point load."""
    d = spec.pin_diameter_in
    shear = pin_shear_check(force, d, 2, spec.pin_shear_allowable_psi)
    moment = abs(force) * spec.pin_span_in / 4
    bearing = abs(force) / (d * spec.plate_thickness_in)
    return {
        "pin_shear": _check(shear["demand_psi"], shear["capacity_psi"]),
        "pin_bending": _check(
            moment * 32 / (math.pi * d**3), spec.pin_bending_allowable_psi
        ),
        "pin_bearing": _check(bearing, spec.bearing_allowable_psi),
    }


def ring_weld(actions, od, spec: Hardware):
    """Envelope of resultant traction over a full circular weld throat."""
    require_positive(od=od)
    n, vy, vz, torque, my, mz = actions
    # Thin ring: I = A r²/2 and J = A r². Factor out the throat area.
    normal = abs(n) + 4 * math.hypot(my, mz) / od
    shear = math.hypot(vy, vz) + 2 * abs(torque) / od
    weld = weld_throat_check(
        math.hypot(normal, shear),
        math.pi * od,
        spec.weld_throat_in,
        spec.weld_allowable_psi,
    )
    return _check(weld["demand_psi"], weld["capacity_psi"])

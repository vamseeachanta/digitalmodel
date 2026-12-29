"""Landing string inside a marine riser: axial force ledger and axial-force stretch.

Issue 3946. A vertical, piecewise-uniform string hangs from the
hook; sections are listed top to bottom. The calculation is static and uses
hydrostatic pressure only.

Coordinates, units and sign convention
--------------------------------------
* ``z`` is depth below the string top in m, positive downward. Both fluid
  columns are taken as full to ``z = 0``; the external gauge pressure there is
  zero and the internal gauge pressure is the supplied surface pressure.
* SI units only: m, kg/m3, Pa, N, m/s2. A :class:`Quantity` whose ``unit`` is
  not the expected SI symbol is rejected; no conversion is attempted.
* Tension is positive. Every density, gravity, modulus and force is an explicit
  input carrying a unit, a status (``cited`` or ``assumed``) and a source. There
  are no defaults.

Equations, per section with outer diameter ``D`` and wall ``t``
---------------------------------------------------------------
* ``A_o = pi D**2/4``, ``A_i = pi (D - 2t)**2/4``, ``A_s = A_o - A_i``.
* ``p_o(z) = rho_o g z``; ``p_i(z) = p_s + rho_i g z`` (OpenStax, University
  Physics Volume 1, first edition (2016), section 14.1).
* Effective tension ``Te = Tw - p_i A_i + p_o A_o`` (wall tension ``Tw``).
  ``Te`` is continuous across a section change in hydrostatic fluid; ``Tw``
  steps there by ``-p_o dA_o + p_i dA_i``, so both are reported at both ends
  of every section.
* Effective weight per length ``w_e = g (rho_s A_s + rho_i A_i - rho_o A_o)``
  (Archimedes, ibid. section 14.4), so ``Te_top = Te_bottom + w_e L``.
* Boundary condition: ``Te`` at the bottom of the lowest section equals the
  payload force plus overpull. The payload force shall be an effective force
  (weight in fluid of hanger and completion with the end-pressure terms of the
  tool interface included); any other ``load_basis`` is rejected. The overpull
  reacts at the string bottom (for example a landed hanger or a stuck point),
  so it raises the force along the whole string.
* Axial wall stress ``sigma_a = Tw / A_s`` (ibid. section 12.3, equation 12.34).
* Hook load ``H = Tw(0) - p_s A_i(0)``: the surface pressure acting on the top
  cap lifts the cap by ``p_s A_i`` and is reacted by the wall, not the hook.
* Axial-force stretch ``delta = sum (Tw_top + Tw_bottom)/2 * L / (E A_s)``
  (ibid. equation 12.36). ``Tw`` is linear within a section, so the end
  average is exact. In air without pressure this reduces to
  ``P L/(E A) + w L**2/(2 E A)``.

Not established by this slice
-----------------------------
Pressure-driven Poisson strain (the stretch is the axial-force contribution
only, not the total pressurized-string elongation), slip-crush, dynamic heave loads, and
shear or seal operations in the BOP.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common import validate as _v

STATUSES = ("cited", "assumed")


@dataclass(frozen=True)
class Quantity:
    """A numeric input with its unit, status (``cited``/``assumed``) and source."""

    value: float
    unit: str
    status: str
    source: str


@dataclass(frozen=True)
class StringSection:
    """A uniform pipe section; geometry in m, density kg/m3, modulus Pa."""

    name: str
    outer_diameter: Quantity
    wall_thickness: Quantity
    length: Quantity
    steel_density: Quantity
    youngs_modulus: Quantity


@dataclass(frozen=True)
class Payload:
    """Force at the string bottom in N; ``load_basis`` must be ``effective``."""

    force: Quantity
    load_basis: str


@dataclass(frozen=True)
class LandingStringCase:
    sections: tuple[StringSection, ...]
    payload: Payload
    internal_fluid_density: Quantity
    external_fluid_density: Quantity
    internal_surface_pressure: Quantity
    overpull: Quantity
    gravity: Quantity


@dataclass(frozen=True)
class SectionResult:
    name: str
    depth_top_m: float
    depth_bottom_m: float
    effective_tension_top_n: float
    effective_tension_bottom_n: float
    wall_tension_top_n: float
    wall_tension_bottom_n: float
    axial_stress_top_pa: float
    axial_stress_bottom_pa: float
    stretch_m: float


@dataclass(frozen=True)
class LandingStringResult:
    sections: tuple[SectionResult, ...]
    hook_load_n: float
    axial_stretch_m: float


def _value(qty: Quantity, name: str, unit: str, *, positive: bool = False) -> float:
    """Validate unit, status, source and finiteness; return the value."""
    if not isinstance(qty, Quantity):
        raise ValueError(f"{name}: expected a Quantity")
    if qty.unit != unit:
        raise ValueError(f"{name}: unit {qty.unit!r} given, {unit!r} required")
    if qty.status not in STATUSES:
        raise ValueError(f"{name}: status must be one of {STATUSES}")
    if not isinstance(qty.source, str) or not qty.source.strip():
        raise ValueError(f"{name}: source is required")
    v = qty.value
    if isinstance(v, bool) or not isinstance(v, (int, float)) or not math.isfinite(v):
        raise ValueError(f"{name}: value must be a finite number")
    if v < 0 or (positive and v == 0):
        raise ValueError(f"{name}: value must be {'> 0' if positive else '>= 0'}")
    return float(v)


def _section_numbers(s: StringSection) -> dict[str, float]:
    od = _value(s.outer_diameter, f"{s.name}.outer_diameter", "m", positive=True)
    wall = _value(s.wall_thickness, f"{s.name}.wall_thickness", "m", positive=True)
    if wall >= od / 2:
        raise ValueError(
            f"{s.name}.wall_thickness: must be less than half the outer diameter"
        )
    a_o = math.pi * od**2 / 4
    a_i = math.pi * (od - 2 * wall) ** 2 / 4
    return {
        "a_o": a_o,
        "a_i": a_i,
        "a_s": a_o - a_i,
        "length": _value(s.length, f"{s.name}.length", "m", positive=True),
        "rho_s": _value(
            s.steel_density, f"{s.name}.steel_density", "kg/m3", positive=True
        ),
        "e": _value(s.youngs_modulus, f"{s.name}.youngs_modulus", "Pa", positive=True),
    }


def analyse_landing_string(case: LandingStringCase) -> LandingStringResult:
    """Return the force ledger, axial stress, stretch and hook load of ``case``."""
    if not case.sections:
        raise ValueError("sections: at least one section is required")
    if case.payload.load_basis != "effective":
        raise ValueError(
            "payload.load_basis: must be 'effective' (weight in fluid "
            "including tool-interface end-pressure terms)"
        )
    g = _value(case.gravity, "gravity", "m/s2", positive=True)
    rho_i = _value(case.internal_fluid_density, "internal_fluid_density", "kg/m3")
    rho_o = _value(case.external_fluid_density, "external_fluid_density", "kg/m3")
    p_s = _value(case.internal_surface_pressure, "internal_surface_pressure", "Pa")
    te = _value(case.payload.force, "payload.force", "N") + _value(
        case.overpull, "overpull", "N"
    )
    nums = [_section_numbers(s) for s in case.sections]
    z = sum(n["length"] for n in nums)
    out: list[SectionResult] = []
    for s, n in zip(reversed(case.sections), reversed(nums)):
        # The top boundary is exact. Subtracting lengths in reverse can leave
        # a negative roundoff depth and hence a negative surface pressure.
        z_top = 0.0 if len(out) == len(nums) - 1 else z - n["length"]

        def wall(te_z: float, depth: float) -> float:
            return (
                te_z
                - rho_o * g * depth * n["a_o"]
                + (p_s + rho_i * g * depth) * n["a_i"]
            )

        w_e = g * (n["rho_s"] * n["a_s"] + rho_i * n["a_i"] - rho_o * n["a_o"])
        te_top = te + w_e * n["length"]
        tw_top, tw_bot = wall(te_top, z_top), wall(te, z)
        stretch = (tw_top + tw_bot) / 2 * n["length"] / (n["e"] * n["a_s"])
        out.append(
            SectionResult(
                s.name,
                z_top,
                z,
                te_top,
                te,
                tw_top,
                tw_bot,
                tw_top / n["a_s"],
                tw_bot / n["a_s"],
                stretch,
            )
        )
        te, z = te_top, z_top
    out.reverse()
    hook = out[0].wall_tension_top_n - p_s * nums[0]["a_i"]
    return LandingStringResult(tuple(out), hook, sum(r.stretch_m for r in out))


@dataclass(frozen=True)
class BoreStress:
    """Bore principal stresses and yield utilisation, tension positive."""

    axial_pa: float
    hoop_pa: float
    radial_pa: float
    von_mises_pa: float
    utilisation: float


def bore_stress(od_m: float, wall_m: float, axial_pa: float, inside_pa: float,
                outside_pa: float, yield_pa: float, allowable_ratio: float) -> BoreStress:
    """Evaluate a section end using true wall axial stress, without bending.

    With a and b the bore and outer radii, Lame hoop stress at a is
    (pi*(a^2+b^2)-2*po*b^2)/(b^2-a^2). Radial stress is -pi.
    The equivalent stress is the norm of the principal differences over
    sqrt(2). Utilisation is relative to yield times the supplied ratio.
    """
    values = (od_m, wall_m, axial_pa, inside_pa, outside_pa, yield_pa, allowable_ratio)
    try:
        od_m, wall_m, axial_pa, inside_pa, outside_pa, yield_pa, allowable_ratio = (
            _v.finite("bore stress input", value) for value in values)
    except TypeError as exc:
        raise ValueError(str(exc)) from None
    if not 0 < 2*wall_m < od_m or min(inside_pa, outside_pa) < 0:
        raise ValueError("require a positive bore and nonnegative pressures")
    if yield_pa <= 0 or not 0 < allowable_ratio <= 1:
        raise ValueError("require positive yield and allowable ratio in (0, 1]")
    b = od_m / 2
    a = b - wall_m
    hoop = (inside_pa*(a*a + b*b) - 2*outside_pa*b*b) / (wall_m*(a+b))
    radial = -inside_pa
    vm = math.hypot(axial_pa-hoop, hoop-radial, radial-axial_pa) / math.sqrt(2)
    return BoreStress(axial_pa, hoop, radial, vm, vm / (yield_pa * allowable_ratio))

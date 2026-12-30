# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

r"""Quasi-static closed-form J-tube pull-in screen in m, kN, kN/m and MPa.

The screen follows the conventions of ``shore_approach``: tension in kN is
positive, submerged weight in kN/m is positive downwards, the friction
coefficient is the dimensionless ratio of sliding resistance to normal
load, and the bend uses the same balance as ``shore_approach.hdd_pull``,
``dT/ds = w sin(phi) + mu |w cos(phi) - T/R|``, extended here to bends of
either hand and solved in closed form.

Geometry
--------
The path lies in one vertical plane and runs from the bellmouth (s = 0) to
the top of the J-tube, the direction in which the line is pulled. ``phi``
is the inclination of that direction of travel above horizontal, so the
unit tangent is ``t = (cos phi, sin phi)`` and the in-plane normal is
``nu = dt/dphi = (-sin phi, cos phi)``. On a circular arc of centreline
radius ``R`` the inclination changes as ``dphi/ds = eps / R`` with
``eps = +1`` when ``phi`` increases along travel and ``-1`` when it
decreases. The centre of curvature lies on the ``eps * nu`` side.

Equilibrium of a line element
-----------------------------
A line element ``ds`` of effective tension ``T`` and submerged weight ``w``
slides towards the top against Coulomb friction ``mu``. The wall applies a
normal force ``N`` per unit length along ``nu`` and a friction force
``mu |N|`` per unit length along ``-t``. With ``d(T t)/ds = T' t + T eps/R nu``
and ``z . t = sin phi``, ``z . nu = cos phi``:

* normal:      ``T eps / R - w cos phi + N = 0``, so ``N = -g`` with
  ``g = eps T / R - w cos phi``. The contact force per length is
  ``q = |g|``. The line bears on the intrados (inner wall, towards the
  centre of curvature) when ``eps * g > 0`` and on the extrados otherwise.
* tangential:  ``dT/ds = w sin phi + mu q``.

On a straight (``R`` infinite) this reduces to
``dT/ds = w sin phi + mu w |cos phi|``, so a straight adds the weight
component ``w L sin phi`` and the sliding friction ``mu w |cos phi| L``.

Closed form round a bend
------------------------
While the contact side does not change, write ``sigma = sign(g)``. With
``ds = eps R dphi`` the tangential balance becomes a linear first-order
equation in ``phi``::

    dT/dphi = a T + b sin(phi) + c cos(phi),
    a = mu sigma,   b = eps w R,   c = -eps mu sigma w R.

A particular solution ``T_p = A cos(phi) + B sin(phi)`` requires
``-A - a B = b`` and ``B - a A = c``, so::

    A = -(b + a c) / (1 + a^2),   B = (c - a b) / (1 + a^2),
    T(phi) = T_p(phi) + (T_0 - T_p(phi_0)) exp(a (phi - phi_0)).

Limits that the tests check:

* ``mu = 0``: ``T = T_0 + w R eps (cos phi_0 - cos phi)``, which is the
  weight times the vertical rise of the arc; no friction is generated.
* ``w = 0``: ``g = eps T / R`` so ``sigma = eps`` and
  ``T = T_0 exp(mu |phi - phi_0|)``, the capstan relation.

Where ``g`` changes sign inside an arc the line moves from one wall to the
other. The switch angle is located by bisection on the closed form and the
solution restarts there with the other sign; ``dT/ds`` is continuous across
the switch because ``q = 0`` there.

Product in the bend
-------------------
The product centreline is taken to conform to the wall it bears on: radius
``R - c_r`` on the intrados and ``R + c_r`` on the extrados, with ``c_r`` the
radial clearance (tube inner radius minus product outer radius). An arc
on which any intrados contact occurs is assigned curvature ``1 / (R - c_r)``.
The bending stress is ``EI kappa (D_o / 2) / I`` with ``I`` the second
moment of area of the stated annulus; for a homogeneous pipe this equals
``E kappa D_o / 2``. Axial stress is not combined with it.

What the screen leaves out
--------------------------
* Bending stiffness of the product: the line is a string. The extra contact
  forces and pull force at the bend ends, where a stiff product must be
  forced from straight to curved, are not included. No published form for
  that term is used here.
* Ovalisation of the product or tube and any reduction of section modulus.
* Dynamics: inertia, hydrodynamic drag, vessel or boundary motion, and
  stick-slip; the pull is quasi-static at constant sliding.
* Contact concentrations at the pull head, bellmouth flare and clamps,
  deformation of the J-tube, out-of-plane geometry and torsion.
* The catenary outside the tube: back tension at the bellmouth is an input.

No design-code clause is implemented. Friction coefficient, back tension,
radial clearance (``jtube_pull_in``) and the allowable bending stress
(``check_bending``) are inputs with a stated basis; none has a default.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
import numbers
from typing import NamedTuple

from digitalmodel.common.limits import within_limit
from digitalmodel.common.safety_cautions import CAUTIONS

_KPA_PER_MPA = 1000.0
_SAMPLES_PER_ARC = 256
_KINK_TOLERANCE_RAD = 1e-6
_MAX_SWITCHES = 16

EXCLUDED_EFFECTS = (
    "product bending stiffness: extra force and contact at the bend ends",
    "ovalisation of product and tube",
    "dynamics: inertia, drag, boundary and vessel motion, stick-slip",
    "contact concentrations at pull head, bellmouth flare and clamps",
    "J-tube deflection, out-of-plane geometry and torsion",
    "catenary outside the tube (back tension is an input)",
)


class Declared(NamedTuple):
    """An input value with the stated basis it was taken from."""

    value: float
    basis: str


@dataclass(frozen=True)
class Straight:
    """Straight tube length at a fixed inclination of travel above horizontal."""

    length_m: float
    inclination_rad: float

    @property
    def start_inclination_rad(self) -> float:
        return self.inclination_rad

    @property
    def end_inclination_rad(self) -> float:
        return self.inclination_rad


@dataclass(frozen=True)
class Arc:
    """Circular tube bend on its centreline, inclinations in the travel direction."""

    radius_m: float
    start_inclination_rad: float
    end_inclination_rad: float

    @property
    def length_m(self) -> float:
        return self.radius_m * abs(self.end_inclination_rad - self.start_inclination_rad)


@dataclass(frozen=True)
class Product:
    """Section properties of the pulled product for the bend check."""

    outer_diameter_m: float
    inner_diameter_m: float
    bending_stiffness_kn_m2: float

    @property
    def second_moment_m4(self) -> float:
        return math.pi * (self.outer_diameter_m**4 - self.inner_diameter_m**4) / 64


@dataclass(frozen=True)
class LineSection:
    """Length of pulled line with uniform submerged weight, listed from the bellmouth.

    ``product`` is supplied for sections whose bending stress is checked
    (the product), and left out for the pull wire or pull head.
    """

    name: str
    length_m: float
    submerged_weight_kn_m: float
    product: Product | None = None


def _finite(name: str, value: float) -> float:
    # numbers.Real admits NumPy scalars such as int32 and float32. Callers use
    # the returned float, never the original, so fixed-width types cannot wrap.
    # np.timedelta64 subclasses np.signedinteger, so it passes the Real check;
    # a NumPy dtype kind outside integer/float (m = timedelta, M = datetime)
    # is refused, or a duration would be read as kN or m.
    dtype = getattr(value, "dtype", None)
    if (
        isinstance(value, bool)
        or not isinstance(value, numbers.Real)
        or (dtype is not None and getattr(dtype, "kind", None) not in ("i", "u", "f"))
    ):
        raise ValueError(f"{name} must be a real number")
    try:
        result = float(value)
    except (TypeError, ValueError, OverflowError):
        # e.g. an int too large for a float (10**400).
        raise ValueError(f"{name} must be finite") from None
    if not math.isfinite(result):
        raise ValueError(f"{name} must be finite")
    return result


def _declared(name: str, item: Declared, *, positive: bool) -> float:
    if not isinstance(item, Declared):
        raise ValueError(f"{name} must be Declared(value, basis)")
    if not isinstance(item.basis, str) or not item.basis.strip():
        raise ValueError(f"{name} requires a stated basis")
    value = _finite(name, item.value)
    if value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be {'positive' if positive else 'nonnegative'}")
    return value


def _check_path(path: list, clearance_m: float) -> list:
    """Validate the path and return copies whose fields are Python floats.

    The copies are used for all later arithmetic: fixed-width NumPy scalars
    such as ``uint8`` would otherwise wrap in ``Arc.length_m`` and the splits.
    """
    if not path:
        raise ValueError("The J-tube path needs at least one segment")
    previous = None
    clean = []
    for index, segment in enumerate(path):
        if isinstance(segment, Straight):
            length = _finite("Straight length_m", segment.length_m)
            if length <= 0:
                raise ValueError("Straight length_m must be positive")
            angles = (_finite("inclination_rad", segment.inclination_rad),)
            segment = Straight(length, angles[0])
        elif isinstance(segment, Arc):
            radius = _finite("Arc radius_m", segment.radius_m)
            if radius <= 0:
                raise ValueError("Arc radius_m must be positive")
            if clearance_m >= radius:
                raise ValueError("Radial clearance must be smaller than the bend radius")
            angles = (
                _finite("inclination_rad", segment.start_inclination_rad),
                _finite("inclination_rad", segment.end_inclination_rad),
            )
            if angles[0] == angles[1]:
                raise ValueError("Arc must turn through a nonzero angle")
            segment = Arc(radius, *angles)
        else:
            raise ValueError(f"Path segment {index} must be a Straight or an Arc")
        for angle in angles:
            if abs(angle) > math.pi:
                raise ValueError("Inclinations must lie in [-pi, pi]")
        if previous is not None and abs(
            segment.start_inclination_rad - previous
        ) > _KINK_TOLERANCE_RAD:
            raise ValueError(
                f"Path kinks between segments {index - 1} and {index}; "
                "a string model cannot carry a point bend"
            )
        previous = segment.end_inclination_rad
        clean.append(segment)
    return clean


def _check_line(line: list, path_length_m: float) -> list[LineSection]:
    """Validate the line and return copies whose numeric fields are Python floats."""
    if not line:
        raise ValueError("At least one line section is required")
    clean = []
    for section in line:
        if not isinstance(section, LineSection):
            raise ValueError("Line sections must be LineSection")
        length = _finite(f"{section.name} length_m", section.length_m)
        if length <= 0:
            raise ValueError(f"{section.name} length_m must be positive")
        weight = _finite(
            f"{section.name} submerged_weight_kn_m", section.submerged_weight_kn_m
        )
        product = section.product
        if product is not None:
            if not isinstance(product, Product):
                raise ValueError(f"{section.name} product must be a Product")
            outer = _finite("outer_diameter_m", product.outer_diameter_m)
            inner = _finite("inner_diameter_m", product.inner_diameter_m)
            stiffness = _finite("bending_stiffness_kn_m2", product.bending_stiffness_kn_m2)
            if outer <= 0 or inner < 0 or inner >= outer:
                raise ValueError("Product diameters need 0 <= inner < outer")
            if stiffness <= 0:
                raise ValueError("Product bending stiffness must be positive")
            product = Product(outer, inner, stiffness)
        clean.append(LineSection(section.name, length, weight, product))
    if sum(section.length_m for section in clean) < path_length_m * (1 - 1e-12):
        raise ValueError("Line sections must fill the J-tube path from the bellmouth")
    return clean


def _split(segment, start_m: float, end_m: float):
    """Return the part of a segment between two arc lengths from its start."""
    if isinstance(segment, Straight):
        return Straight(end_m - start_m, segment.inclination_rad)
    direction = math.copysign(
        1.0, segment.end_inclination_rad - segment.start_inclination_rad
    )
    phi0 = segment.start_inclination_rad
    return Arc(
        segment.radius_m,
        phi0 + direction * start_m / segment.radius_m,
        phi0 + direction * end_m / segment.radius_m,
    )


def _occupied(path: list, line: list) -> list[tuple[int, object, LineSection]]:
    """Split the path at the line-section boundaries, from the bellmouth upwards."""
    boundaries = []
    position = 0.0
    for section in line:
        boundaries.append((position, position + section.length_m, section))
        position += section.length_m
    pieces = []
    start = 0.0
    for index, segment in enumerate(path):
        end = start + segment.length_m
        for low, high, section in boundaries:
            a, b = max(start, low), min(end, high)
            if b - a > 1e-12:
                pieces.append((index, _split(segment, a - start, b - start), section))
        start = end
    return pieces


def _arc_solution(tension0, phi0, eps, sigma, mu, weight, radius):
    """Closed-form tension along an arc while the contact side is fixed."""
    a = mu * sigma
    b = eps * weight * radius
    c = -eps * mu * sigma * weight * radius
    big_a = -(b + a * c) / (1 + a * a)
    big_b = (c - a * b) / (1 + a * a)

    def particular(phi):
        return big_a * math.cos(phi) + big_b * math.sin(phi)

    constant = tension0 - particular(phi0)
    return lambda phi: particular(phi) + constant * math.exp(a * (phi - phi0))


def _contact_sign(tension, phi, eps, weight, radius):
    g = eps * tension / radius - weight * math.cos(phi)
    scale = max(abs(tension) / radius, abs(weight), 1e-300)
    if abs(g) > 1e-12 * scale:
        return 1.0 if g > 0 else -1.0
    # At g = 0, dg/ds = 2 eps w sin(phi) / R decides the side the line moves to.
    lead = eps * weight * math.sin(phi)
    return 1.0 if lead >= 0 else -1.0


def _arc(arc: Arc, tension0: float, weight: float, mu: float) -> dict:
    radius = arc.radius_m
    phi0, phi1 = arc.start_inclination_rad, arc.end_inclination_rad
    eps = 1.0 if phi1 > phi0 else -1.0
    phi, tension = phi0, tension0
    max_q, min_t, intrados, extrados = 0.0, tension0, False, False
    switches = []
    sigma = _contact_sign(tension, phi, eps, weight, radius)
    for _ in range(_MAX_SWITCHES + 1):
        solution = _arc_solution(tension, phi, eps, sigma, mu, weight, radius)

        def demand(p, solution=solution, sigma=sigma):
            return sigma * (eps * solution(p) / radius - weight * math.cos(p))

        def slope(p):
            return weight * math.sin(p) + mu * demand(p)

        grid = [phi + (phi1 - phi) * k / _SAMPLES_PER_ARC for k in range(_SAMPLES_PER_ARC + 1)]
        # Between zeros of cos(p) + mu*sigma*sin(p) the integrating
        # factor times dT/ds is monotone. Include 0 to bracket contact changes.
        shift = math.atan(mu * sigma)
        grid.extend(p for p in (0, shift - math.pi/2, shift + math.pi/2)
                    if min(phi, phi1) < p < max(phi, phi1))
        grid.sort(reverse=eps < 0)
        switch = None
        for left, right in zip(grid, grid[1:]):
            if demand(right) < -1e-12 * max(abs(solution(right)) / radius, abs(weight), 1e-300):
                low, high = left, right
                for _ in range(100):
                    mid = 0.5 * (low + high)
                    if demand(mid) >= 0:
                        low = mid
                    else:
                        high = mid
                right = switch = 0.5 * (low + high)
            if slope(left) < 0 < slope(right):
                low, high = left, right
                for _ in range(60):
                    mid = (low + high) / 2
                    if slope(mid) < 0:
                        low = mid
                    else:
                        high = mid
                min_t = min(min_t, solution(mid))
            q = abs(eps * solution(right) / radius - weight * math.cos(right))
            max_q = max(max_q, q, abs(eps * solution(left) / radius - weight * math.cos(left)))
            min_t = min(min_t, solution(right))
            if switch is not None:
                break
        if eps * sigma > 0:
            intrados = True
        else:
            extrados = True
        if switch is None:
            return {
                "end_tension_kn": solution(phi1),
                "min_tension_kn": min_t,
                "max_contact_kn_m": max_q,
                "intrados_contact": intrados,
                "extrados_contact": extrados,
                "contact_switch_inclinations_rad": switches,
            }
        tension = solution(switch)
        min_t = min(min_t, tension)
        phi = switch
        sigma = -sigma
        switches.append(switch)
    raise ValueError("Contact side changes too often on one arc; refine the path")


def jtube_pull_in(
    path: list,
    line: list[LineSection],
    *,
    friction: Declared,
    back_tension_kn: Declared,
    radial_clearance_m: Declared,
) -> dict:
    """Pull force at the top of a J-tube and product curvature in the bends.

    Args:
        path: Straights and arcs, tangent-continuous, from the bellmouth to
            the top of the J-tube in the direction of pull.
        line: Pulled line sections from the bellmouth upwards; they must
            fill the path. Line beyond the top of the path is ignored.
        friction: Sliding friction coefficient between line and tube.
        back_tension_kn: Effective tension in the line at the bellmouth.
        radial_clearance_m: Tube inner radius minus product outer radius.

    Returns:
        Top effective tension, its split into back tension, submerged
        weight, straight sliding friction and bend friction, per-segment
        results with contact force per length, and product curvature,
        bending moment and bending stress on each occupied arc. Compare
        the stress with an allowable through ``check_bending``. The ``caution``
        gives a pipe handling precaution and its source.

    Raises:
        ValueError: An input is missing a basis, is non-finite or is
            physically impossible, the path kinks, or the line would need
            compression, which a tension-only string cannot represent.
    """
    mu = _declared("friction", friction, positive=False)
    back = _declared("back_tension_kn", back_tension_kn, positive=False)
    clearance = _declared("radial_clearance_m", radial_clearance_m, positive=False)
    path = _check_path(path, clearance)
    path_length = sum(segment.length_m for segment in path)
    line = _check_line(line, path_length)

    tension = back
    weight_total = straight_friction = bend_friction = rise_total = 0.0
    rows = []
    for index, piece, section in _occupied(path, line):
        weight = section.submerged_weight_kn_m
        start = tension
        if isinstance(piece, Straight):
            rise = piece.length_m * math.sin(piece.inclination_rad)
            friction_force = mu * abs(weight * math.cos(piece.inclination_rad)) * piece.length_m
            tension = start + weight * rise + friction_force
            straight_friction += friction_force
            row = {
                "kind": "straight",
                "max_contact_kn_m": abs(weight * math.cos(piece.inclination_rad)),
            }
            low = min(start, tension)
        else:
            rise = (
                piece.radius_m
                * (math.cos(piece.start_inclination_rad) - math.cos(piece.end_inclination_rad))
                * (1 if piece.end_inclination_rad > piece.start_inclination_rad else -1)
            )
            result = _arc(piece, start, weight, mu)
            tension = result["end_tension_kn"]
            friction_force = tension - start - weight * rise
            bend_friction += friction_force
            low = result.pop("min_tension_kn")
            row = {"kind": "arc", "radius_m": piece.radius_m, **result}
            row.pop("end_tension_kn")
            if section.product is not None:
                radius = piece.radius_m + (-clearance if row["intrados_contact"] else clearance)
                product = section.product
                curvature = 1.0 / radius
                moment = product.bending_stiffness_kn_m2 * curvature
                stress = (
                    moment * product.outer_diameter_m / 2 / product.second_moment_m4
                    / _KPA_PER_MPA
                )
                row.update(
                    product_radius_m=radius,
                    curvature_1_m=curvature,
                    bending_moment_knm=moment,
                    bending_stress_mpa=stress,
                )
        if low < -1e-9:
            raise ValueError(
                f"Segment {index} ({section.name}) requires compression; "
                "a tension-only string cannot represent it"
            )
        weight_total += weight * rise
        rise_total += rise
        row.update(
            segment=index,
            line_section=section.name,
            length_m=piece.length_m,
            rise_m=rise,
            start_tension_kn=start,
            end_tension_kn=tension,
            weight_kn=weight * rise,
            friction_kn=friction_force,
        )
        rows.append(row)

    peak = max(
        (row["bending_stress_mpa"] for row in rows if "bending_stress_mpa" in row),
        default=None,
    )
    return {
        "top_tension_kn": tension,
        "components_kn": {
            "back_tension": back,
            "submerged_weight": weight_total,
            "straight_friction": straight_friction,
            "bend_friction": bend_friction,
        },
        "path_length_m": path_length,
        "rise_m": rise_total,
        "segments": rows,
        "max_bend_contact_kn_m": max(
            (row["max_contact_kn_m"] for row in rows if row["kind"] == "arc"), default=None
        ),
        "peak_bending_stress_mpa": peak,
        "inputs": {
            "friction": friction,
            "back_tension_kn": back_tension_kn,
            "radial_clearance_m": radial_clearance_m,
        },
        "excluded": EXCLUDED_EFFECTS,
        "caution": CAUTIONS["jtube_pull_in"],
    }


def check_bending(result: dict, allowable_bending_stress_mpa: Declared) -> dict:
    """Compare the peak product bending stress of a screen with an allowable.

    Args:
        result: Output of ``jtube_pull_in``.
        allowable_bending_stress_mpa: Allowable bending stress with its basis.

    Returns:
        Peak stress, the allowable with its basis, utilisation and a status
        of ``within_allowable``, ``exceeds_allowable`` or ``not_evaluated``
        when no product occupies an arc.
    """
    allowable = _declared(
        "allowable_bending_stress_mpa", allowable_bending_stress_mpa, positive=True
    )
    peak = result["peak_bending_stress_mpa"]
    if peak is None:
        utilisation, status = None, "not_evaluated"
    else:
        utilisation = peak / allowable
        status = "within_allowable" if within_limit(peak, allowable) else "exceeds_allowable"
    return {
        "peak_bending_stress_mpa": peak,
        "allowable": allowable_bending_stress_mpa,
        "utilisation": utilisation,
        "status": status,
    }

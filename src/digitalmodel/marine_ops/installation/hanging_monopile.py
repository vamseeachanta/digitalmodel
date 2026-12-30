# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Coupled sway of a jack-up and the monopile hanging in its crane and gripper.

The model is planar and linear, with three degrees of freedom::

    q = [x_j, x_g, theta]

``x_j`` is the sway of the hull, gripper and crane tip (the hull does not
rotate). ``x_g`` and ``theta`` are the sway of the pile centre of gravity and the
pile rotation. The pile is a rigid body. The springs are the jack-up legs, the
gripper, the hoist wire (as a pendulum) and, below the seabed, the soil.

The position of the pile is given by its tip depth below still water. Soil
penetration is the tip depth less the water depth, when that is positive. Along
the pile, ``s`` is measured upward from the tip.

SI units throughout: m, kg, N, s, rad. Time dependence is exp(i omega t).
The basis, the checks and the limits are in
``docs/domains/installation/hanging-monopile-lowering.md``.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, fields
from typing import Any, Mapping, Sequence

import numpy as np
from scipy.linalg import eigh

GRAVITY = 9.81
_GAUSS_X, _GAUSS_W = np.polynomial.legendre.leggauss(8)


def _check(instance: Any, positive: Sequence[str], nonnegative: Sequence[str] = ()) -> None:
    for item in fields(instance):
        value = getattr(instance, item.name)
        if item.name not in (*positive, *nonnegative):
            continue
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{item.name} must be a finite number, got {value!r}")
        if value < 0 or (value == 0 and item.name in positive):
            bound = "positive" if item.name in positive else "zero or positive"
            raise ValueError(f"{item.name} must be {bound}, got {value!r}")


@dataclass(frozen=True)
class Pile:
    """Uniform open-ended steel tube."""

    mass_kg: float
    length_m: float
    diameter_m: float
    steel_density_kg_m3: float = 7850.0
    youngs_modulus_Pa: float = 2.1e11

    def __post_init__(self) -> None:
        _check(self, [item.name for item in fields(self)])
        if self.steel_area_m2 >= self.outer_area_m2:
            raise ValueError("pile mass exceeds that of a solid steel bar of this size")

    @property
    def mass_per_length_kg_m(self) -> float:
        return self.mass_kg / self.length_m

    @property
    def steel_area_m2(self) -> float:
        return self.mass_per_length_kg_m / self.steel_density_kg_m3

    @property
    def outer_area_m2(self) -> float:
        return math.pi * self.diameter_m**2 / 4.0

    @property
    def inner_area_m2(self) -> float:
        return self.outer_area_m2 - self.steel_area_m2

    @property
    def wall_thickness_m(self) -> float:
        return (self.diameter_m - math.sqrt(4.0 * self.inner_area_m2 / math.pi)) / 2.0

    @property
    def bending_stiffness_Nm2(self) -> float:
        inner = math.sqrt(4.0 * self.inner_area_m2 / math.pi)
        return self.youngs_modulus_Pa * math.pi * (self.diameter_m**4 - inner**4) / 64.0


@dataclass(frozen=True)
class Crane:
    """Crane tip and gripper, both fixed to the hull. Elevations are above still water."""

    tip_elevation_m: float
    gripper_elevation_m: float
    gripper_stiffness_N_m: float

    def __post_init__(self) -> None:
        _check(self, ["tip_elevation_m", "gripper_elevation_m", "gripper_stiffness_N_m"])


@dataclass(frozen=True)
class JackUp:
    """Elevated hull on equal vertical legs.

    The leg is fixed against rotation at the hull and held by a rotational spring
    at the spudcan. ``leg_bending_stiffness_Nm2`` is an equivalent value that also
    carries the shear and connection flexibility of the real leg.
    """

    hull_mass_kg: float
    leg_count: int
    hull_elevation_m: float
    leg_mass_per_length_kg_m: float
    leg_bending_stiffness_Nm2: float
    spudcan_rotational_stiffness_Nm_rad: float
    spudcan_depth_m: float
    leg_hydrodynamic_diameter_m: float
    leg_inertia_coefficient: float
    leg_positions_m: tuple[float, ...]

    def __post_init__(self) -> None:
        _check(
            self,
            ["hull_mass_kg", "hull_elevation_m", "leg_bending_stiffness_Nm2", "leg_hydrodynamic_diameter_m"],
            ["leg_mass_per_length_kg_m", "spudcan_rotational_stiffness_Nm_rad", "spudcan_depth_m"],
        )
        if isinstance(self.leg_count, bool) or not isinstance(self.leg_count, int) or self.leg_count < 3:
            raise ValueError("leg_count must be an integer of at least 3")
        if not (math.isfinite(self.leg_inertia_coefficient) and self.leg_inertia_coefficient >= 1.0):
            raise ValueError("leg_inertia_coefficient must be at least 1")
        object.__setattr__(self, "leg_positions_m", tuple(float(x) for x in self.leg_positions_m))
        if len(self.leg_positions_m) != self.leg_count or not np.isfinite(self.leg_positions_m).all():
            raise ValueError("leg_positions_m needs one finite position for each leg")


@dataclass(frozen=True)
class Site:
    """Water and soil.

    The soil is a bed of lateral springs whose stiffness per unit pile length is
    ``k0 + k1 z`` at depth ``z``. ``self_weight_penetration_m`` is the depth at which
    the soil carries the whole pile and the hook load has fallen to zero.
    """

    water_depth_m: float
    soil_stiffness_N_m2: float
    soil_stiffness_gradient_N_m3: float
    self_weight_penetration_m: float
    water_density_kg_m3: float = 1025.0

    def __post_init__(self) -> None:
        _check(
            self,
            ["water_depth_m", "self_weight_penetration_m", "water_density_kg_m3"],
            ["soil_stiffness_N_m2", "soil_stiffness_gradient_N_m3"],
        )


@dataclass(frozen=True)
class System:
    """The complete model."""

    pile: Pile
    crane: Crane
    jackup: JackUp
    site: Site
    damping_ratio: float = 0.05
    added_mass_coefficient: float = 1.0

    def __post_init__(self) -> None:
        _check(self, ["damping_ratio"], ["added_mass_coefficient"])
        if self.damping_ratio >= 1.0:
            raise ValueError("damping_ratio must be below 1")

    @classmethod
    def from_mapping(cls, data: Mapping[str, Any]) -> "System":
        """Build from the ``pile``, ``crane``, ``jackup``, ``site`` and ``model`` tables."""
        parts = {"pile": Pile, "crane": Crane, "jackup": JackUp, "site": Site}
        missing = sorted(set(parts) - set(data))
        if missing:
            raise ValueError(f"Missing input tables: {missing}")
        try:
            built = {name: kind(**data[name]) for name, kind in parts.items()}
            return cls(**built, **data.get("model", {}))
        except TypeError as exc:
            raise ValueError(f"Input table does not match the model: {exc}") from exc


@dataclass(frozen=True)
class Position:
    """Geometry and vertical loads for one tip depth. Heights are above the pile tip."""

    tip_depth_m: float
    penetration_m: float
    mudline_m: float
    waterline_m: float
    gripper_m: float
    wire_length_m: float
    hook_load_N: float
    soil_load_N: float
    buoyancy_N: float


def position(system: System, tip_depth_m: float) -> Position:
    """Place the pile and share its weight between the hook and the soil.

    Shaft friction grows with depth, so the soil load grows with the square of the
    penetration, and its resultant is one third of the penetration above the tip.
    """
    depth = float(tip_depth_m)
    pile, crane, site = system.pile, system.crane, system.site
    if not math.isfinite(depth) or depth < 0.0:
        raise ValueError("tip depth must be zero or positive")
    gripper = depth + crane.gripper_elevation_m
    if gripper > pile.length_m:
        raise ValueError(f"at tip depth {depth} m the pile top is below the gripper")
    wire = crane.tip_elevation_m - (pile.length_m - depth)
    if wire <= 0.0:
        raise ValueError(f"at tip depth {depth} m the pile top is above the crane tip")
    penetration = max(depth - site.water_depth_m, 0.0)
    weight = pile.mass_kg * GRAVITY
    buoyancy = site.water_density_kg_m3 * GRAVITY * pile.steel_area_m2 * depth
    carried = min((penetration / site.self_weight_penetration_m) ** 2, 1.0)
    soil = carried * (weight - buoyancy)
    return Position(depth, penetration, penetration, depth, gripper, wire,
                    weight - buoyancy - soil, soil, buoyancy)


def _quadrature(lower: float, upper: float) -> tuple[np.ndarray, np.ndarray]:
    half = (upper - lower) / 2.0
    return lower + half * (_GAUSS_X + 1.0), half * _GAUSS_W


def _wave_quadrature(lower, upper, number):
    """Keep k times each strip depth below eight for the cosh profile."""
    count = max(1, math.ceil(number.max() * (upper - lower) / 8))
    edges = np.linspace(lower, upper, count + 1)
    points, weights = _quadrature(edges[:-1, None], edges[1:, None])
    return points.ravel(), weights.ravel()


def leg_length(system: System) -> float:
    """Leg length between the spudcan and the hull."""
    jackup = system.jackup
    return jackup.spudcan_depth_m + system.site.water_depth_m + jackup.hull_elevation_m


def leg_shape(system: System, height_m: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Static leg deflection and slope per unit hull sway, at heights above the spudcan.

    Cubic beam solution: no deflection and a rotational spring at the base, unit
    deflection and no rotation at the hull.
    """
    length = leg_length(system)
    ratio = (system.jackup.spudcan_rotational_stiffness_Nm_rad * length
             / system.jackup.leg_bending_stiffness_Nm2)
    a = 6.0 / (4.0 + ratio)
    b = -a * (1.0 + ratio) / 3.0
    xi = np.asarray(height_m, dtype=float) / length
    return a * (xi + ratio * xi**2 / 2.0) + b * xi**3, (a * (1.0 + ratio * xi) + 3.0 * b * xi**2) / length


def jackup_properties(system: System) -> dict[str, float]:
    """Generalised mass and stiffness of the bare jack-up for unit hull sway.

    The leg stiffness is ``12 EI / L^3 (1 + r) / (4 + r)`` with ``r = k_r L / EI``.
    The hull weight reduces it (P-delta). ``direct_mass_kg`` weights the leg mass by
    the shape itself, not its square, and is used for horizontal equilibrium.
    """
    jackup, site = system.jackup, system.site
    length = leg_length(system)
    ratio = jackup.spudcan_rotational_stiffness_Nm_rad * length / jackup.leg_bending_stiffness_Nm2
    elastic = (jackup.leg_count * 12.0 * jackup.leg_bending_stiffness_Nm2 / length**3
               * (1.0 + ratio) / (4.0 + ratio))
    s, w = _quadrature(0.0, length)
    shape, slope = leg_shape(system, s)
    geometric = jackup.hull_mass_kg * GRAVITY * float(np.sum(w * slope**2))
    total = direct = 0.0
    total += jackup.leg_mass_per_length_kg_m * float(np.sum(w * shape**2))
    direct += jackup.leg_mass_per_length_kg_m * float(np.sum(w * shape))
    s, w = _quadrature(jackup.spudcan_depth_m, jackup.spudcan_depth_m + site.water_depth_m)
    shape, _ = leg_shape(system, s)
    added = ((jackup.leg_inertia_coefficient - 1.0) * site.water_density_kg_m3
             * math.pi * jackup.leg_hydrodynamic_diameter_m**2 / 4.0)
    total += added * float(np.sum(w * shape**2))
    direct += added * float(np.sum(w * shape))
    stiffness = elastic - geometric
    if stiffness <= 0.0:
        raise ValueError("the jack-up is unstable: P-delta exceeds the leg stiffness")
    return {
        "mass_kg": jackup.hull_mass_kg + jackup.leg_count * total,
        "direct_mass_kg": jackup.hull_mass_kg + jackup.leg_count * direct,
        "stiffness_N_m": stiffness,
        "elastic_stiffness_N_m": elastic,
        "geometric_stiffness_N_m": geometric,
    }


def _arm(system: System, height_m: float) -> np.ndarray:
    """Pile displacement at a height above the tip, per unit of each freedom."""
    return np.array([0.0, 1.0, height_m - system.pile.length_m / 2.0])


def gripper_vector(system: System, place: Position) -> np.ndarray:
    """Closing of the gripper (hull less pile) per unit of each freedom."""
    return np.array([1.0, 0.0, 0.0]) - _arm(system, place.gripper_m)


def mass_matrix(system: System, place: Position) -> np.ndarray:
    """Steel, plus the external added mass and the water inside the pile.

    Both water terms act between the waterline and the seabed, or the tip when that
    is higher. A soil plug is not included.
    """
    pile = system.pile
    matrix = np.diag([jackup_properties(system)["mass_kg"], pile.mass_kg,
                      pile.mass_kg * pile.length_m**2 / 12.0])
    water = system.site.water_density_kg_m3 * (
        system.added_mass_coefficient * pile.outer_area_m2 + pile.inner_area_m2)
    for s, w in zip(*_quadrature(place.mudline_m, place.waterline_m)):
        arm = _arm(system, s)
        matrix += water * w * np.outer(arm, arm)
    return matrix


def stiffness_matrix(system: System, place: Position) -> np.ndarray:
    """Legs, gripper, hoist wire, soil and the gravity terms of the pile."""
    pile, site = system.pile, system.site
    matrix = np.zeros((3, 3))
    matrix[0, 0] = jackup_properties(system)["stiffness_N_m"]
    closing = gripper_vector(system, place)
    matrix += system.crane.gripper_stiffness_N_m * np.outer(closing, closing)
    stretch = np.array([1.0, 0.0, 0.0]) - _arm(system, pile.length_m)
    matrix += place.hook_load_N / place.wire_length_m * np.outer(stretch, stretch)
    if place.penetration_m > 0.0:
        for s, w in zip(*_quadrature(0.0, place.penetration_m)):
            depth = place.penetration_m - s
            spring = site.soil_stiffness_N_m2 + site.soil_stiffness_gradient_N_m3 * depth
            arm = _arm(system, s)
            matrix += spring * w * np.outer(arm, arm)
    # Vertical forces on a rotating rigid body: each gives force x height above the tip.
    matrix[2, 2] += (place.hook_load_N * pile.length_m
                     + place.buoyancy_N * place.waterline_m / 2.0
                     + place.soil_load_N * place.penetration_m / 3.0
                     - pile.mass_kg * GRAVITY * pile.length_m / 2.0)
    return matrix


def _periods(stiffness: np.ndarray, mass: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    values, vectors = eigh(stiffness, mass)
    if values[0] <= 0.0:
        raise ValueError("the pile is statically unstable at this position")
    return 2.0 * math.pi / np.sqrt(values), vectors


@dataclass(frozen=True)
class Modes:
    """Natural periods, longest first.

    ``jackup_share[i]`` is the part of the hull freedom carried by coupled mode ``i``.
    The shares add to one.

    ``coupling`` is twice the smaller share of the two slowest modes. It is zero when
    only one of them moves the hull, and one when both move it equally. The third
    mode is the pile bouncing on the gripper; it is faster than the waves.
    """

    place: Position
    coupled_s: np.ndarray
    shapes: np.ndarray
    jackup_share: np.ndarray
    pile_alone_s: np.ndarray
    jackup_alone_s: float

    @property
    def coupling(self) -> float:
        return float(2.0 * self.jackup_share[:2].min())

    @property
    def jackup_mode(self) -> int:
        return int(np.argmax(self.jackup_share))


def natural_modes(system: System, tip_depth_m: float) -> Modes:
    """Coupled periods, and those of each body with the other taken away.

    "Pile alone" holds the hull still. "Jack-up alone" removes the pile, and with it
    the gripper and the wire.
    """
    place = position(system, tip_depth_m)
    mass, stiffness = mass_matrix(system, place), stiffness_matrix(system, place)
    periods, shapes = _periods(stiffness, mass)
    pile_periods, _ = _periods(stiffness[1:, 1:], mass[1:, 1:])
    jackup = jackup_properties(system)
    return Modes(
        place, periods, shapes, mass[0, 0] * shapes[0] ** 2, pile_periods,
        2.0 * math.pi * math.sqrt(jackup["mass_kg"] / jackup["stiffness_N_m"]))


def damping_matrix(system: System, place: Position) -> np.ndarray:
    """The same damping ratio in every coupled mode."""
    mass = mass_matrix(system, place)
    periods, shapes = _periods(stiffness_matrix(system, place), mass)
    weighted = mass @ shapes
    return weighted @ np.diag(4.0 * math.pi * system.damping_ratio / periods) @ weighted.T


@dataclass(frozen=True)
class WaveField:
    """Frequency-dependent wave terms, computed once for a sweep. All are per metre of amplitude."""

    omega_rad_s: np.ndarray
    wave_number_rad_m: np.ndarray
    pile_seabed_load_N_m: np.ndarray
    leg_seabed_load_N_m: np.ndarray
    legs_on_hull_N: np.ndarray = field(repr=False)
    legs_total_N: np.ndarray = field(repr=False)


def wave_field(system: System, omega_rad_s: Sequence[float]) -> WaveField:
    """Linear wave loads: MacCamy-Fuchs on the pile and Morison inertia on the legs.

    The wave crest is at the pile axis at time zero. Each load per unit length varies
    with height z above the seabed as cosh(k z), so its seabed value defines it.
    """
    from digitalmodel.solvers.openfoam.validation.maccamy_fuchs import maccamy_fuchs_force

    omega = np.asarray(omega_rad_s, dtype=float)
    if omega.ndim != 1 or omega.size < 2 or not np.isfinite(omega).all() or omega[0] <= 0 or np.any(np.diff(omega) <= 0):
        raise ValueError("frequencies must be positive, finite and increasing")
    site, jackup = system.site, system.jackup
    depth, density = site.water_depth_m, site.water_density_kg_m3
    number = np.empty_like(omega)
    pile = np.empty(omega.size, dtype=complex)
    for i, value in enumerate(omega):
        wave = maccamy_fuchs_force(2.0, 2.0 * math.pi / value, depth, system.pile.diameter_m,
                                   rho=density, g=GRAVITY)
        number[i] = wave["k"]
        pile[i] = (wave["F_amplitude"] * wave["k"] / math.sinh(wave["kd"])
                   * np.exp(1j * math.radians(wave["phase_lead_velocity_deg"])))
    area = math.pi * jackup.leg_hydrodynamic_diameter_m**2 / 4.0
    leg = 1j * jackup.leg_inertia_coefficient * density * area * omega**2 / np.sinh(number * depth)
    array = np.exp(-1j * np.outer(number, jackup.leg_positions_m)).sum(axis=1)
    z, w = _wave_quadrature(0.0, depth, number)
    shape, _ = leg_shape(system, jackup.spudcan_depth_m + z)
    profile = np.cosh(np.outer(number, z))
    return WaveField(omega, number, pile, leg, leg * array * (profile @ (w * shape)),
                     leg * array * (profile @ w))


def wave_load(system: System, place: Position, waves: WaveField) -> np.ndarray:
    """Load on each freedom per metre of wave amplitude, shape (frequency, 3)."""
    load = np.zeros((waves.omega_rad_s.size, 3), dtype=complex)
    load[:, 0] = waves.legs_on_hull_N
    for s, w in zip(*_wave_quadrature(place.mudline_m, place.waterline_m, waves.wave_number_rad_m)):
        height = s + system.site.water_depth_m - place.tip_depth_m
        strip = waves.pile_seabed_load_N_m * np.cosh(waves.wave_number_rad_m * height) * w
        load += np.outer(strip, _arm(system, s))
    return load


@dataclass(frozen=True)
class Response:
    """Complex response per metre of wave amplitude."""

    omega_rad_s: np.ndarray
    motion: np.ndarray
    gripper_force_N_m: np.ndarray
    base_shear_N_m: np.ndarray


def response(system: System, place: Position, waves: WaveField) -> Response:
    """Solve the frequency-domain equations for motions, gripper force and leg base shear.

    Gripper force is its spring force, positive when the hull pushes the pile. Base
    shear is the total at the spudcans: the leg spring force, plus the wave load and leg
    inertia that the legs pass to the seabed without going through the hull.
    """
    mass, stiffness = mass_matrix(system, place), stiffness_matrix(system, place)
    damping = damping_matrix(system, place)
    omega = waves.omega_rad_s[:, None, None]
    motion = np.linalg.solve(stiffness - omega**2 * mass + 1j * omega * damping,
                             wave_load(system, place, waves)[..., None])[..., 0]
    gripper = system.crane.gripper_stiffness_N_m * (motion @ gripper_vector(system, place))
    jackup = jackup_properties(system)
    shear = (jackup["stiffness_N_m"] * motion[:, 0]
             + waves.legs_total_N - waves.legs_on_hull_N
             + waves.omega_rad_s**2 * (jackup["direct_mass_kg"] - jackup["mass_kg"]) * motion[:, 0])
    return Response(waves.omega_rad_s, motion, gripper, shear)


def jonswap(omega_rad_s: np.ndarray, hs_m: float, tp_s: float, gamma: float = 3.3) -> np.ndarray:
    """JONSWAP density in m2 s/rad, from the spectrum used for crane tip motion."""
    from digitalmodel.marine_ops.installation.crane_tip_motion import _wave_spectrum

    for name, value in (("hs_m", hs_m), ("tp_s", tp_s)):
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be positive")
    if not math.isfinite(gamma) or gamma < 1.0:
        raise ValueError("gamma must be at least 1")
    return _wave_spectrum(np.asarray(omega_rad_s, dtype=float), hs_m, tp_s, "jonswap", gamma)


def standard_deviation(transfer: np.ndarray, spectrum: np.ndarray, omega_rad_s: np.ndarray) -> float:
    """Standard deviation of a response from its transfer function and the wave spectrum."""
    omega = np.asarray(omega_rad_s, dtype=float)
    spec = np.asarray(spectrum, dtype=float)
    if omega.ndim != 1 or omega.size < 2 or omega.shape != spec.shape or np.shape(transfer) != omega.shape:
        raise ValueError("transfer, spectrum and omega_rad_s need matching vectors of at least two samples")
    if not (np.isfinite(omega).all() and (omega >= 0).all()):
        raise ValueError("omega_rad_s must be finite and >= 0")
    if np.any(np.diff(omega) <= 0):
        raise ValueError("omega_rad_s must be strictly increasing")
    if not (np.isfinite(spec).all() and (spec >= 0).all()):
        raise ValueError("spectrum must be finite and >= 0")
    if not np.isfinite(np.asarray(transfer)).all():
        raise ValueError("transfer must be finite")
    density = np.abs(transfer) ** 2 * spectrum
    return math.sqrt(float(np.sum((density[1:] + density[:-1]) / 2.0 * np.diff(omega_rad_s))))

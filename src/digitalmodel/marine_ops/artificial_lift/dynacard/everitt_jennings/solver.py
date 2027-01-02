# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Everitt-Jennings space-marching finite-difference rod-string solver.
# ABOUTME: Converts a surface dynamometer card to a downhole pump card in SI units.
"""Surface-to-downhole card conversion by space-marching finite differences.

The rod string is a damped elastic bar. Given the measured position and load at
the polished rod, the damped wave equation is marched *down* the string one
spatial node at a time until the pump depth is reached. The downhole card is the
last row of that solution.

Two things distinguish this from a naive implementation, and both matter:

1. **Load is rebuilt from strain, never inherited.** The downhole load is
   ``F = EA * du/dx`` evaluated at the pump — Hooke's law on the computed
   displacement field. This is what removes the rod-string vibration harmonics
   from the card and makes a healthy pump card rectangular. Any implementation
   that scales the surface load instead will reproduce every ripple in the
   surface card and cannot diagnose anything.
2. **Damping is per-section and direction-dependent.** Upstroke and downstroke
   damping differ, which is what gives the card its enclosed area. See
   :mod:`.damping`.

The scheme marches in space (``i``) across all time steps (``j``), with the
surface card supplying the boundary rows ``i = 0`` and ``i = 1``. Time is
periodic: one stroke wraps onto itself.

All quantities are SI (m, kg, s, N, Pa). Use :mod:`.units` at the boundary.

Reference: Everitt, T.A. and Jennings, J.W., "An Improved Finite-Difference
Calculation of Downhole Dynamometer Cards for Sucker-Rod Pumps", SPE Production
Engineering, SPE 18189.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Optional, Tuple

import numpy as np
from scipy.signal import savgol_filter

from digitalmodel.common.validate import finite_values, non_negative, non_negative_values, positive

from .damping import estimate_damping_profile
from ..solver_guards import deviation_metadata, validate_stroke

# ---------------------------------------------------------------------------
# Optional numba acceleration of the marching kernel. It is never required: the
# kernel works on whole rows of time steps, which numpy runs fast on its own.
# ---------------------------------------------------------------------------
try:  # pragma: no cover - exercised implicitly by whichever path is installed
    from numba import njit as _njit

    HAS_NUMBA = True
except ImportError:  # pragma: no cover
    HAS_NUMBA = False

    def _njit(*args, **kwargs):
        """No-op stand-in for numba.njit when numba is not installed."""
        def decorator(func):
            return func

        if args and callable(args[0]):
            return args[0]
        return decorator


DEFAULT_NUM_NODES = 100
# The periodic time stencil includes a duplicated endpoint and neighbours.
MIN_CARD_SAMPLES = 4
DEFAULT_SAVGOL_WINDOW = 21
DEFAULT_SAVGOL_ORDER = 5
STEEL_MODULUS_PA = 2.07e11
STEEL_DENSITY_KG_M3 = 7850.0
WATER_DENSITY_KG_M3 = 998.2
GRAVITY_M_S2 = 9.80665


# ---------------------------------------------------------------------------
# Inputs
# ---------------------------------------------------------------------------
@dataclass
class RodString:
    """Tapered rod string, ordered top-of-string first.

    Attributes:
        diameters: Rod body OD per section, m.
        lengths: Length per section, m.
        densities: Material density per section, kg/m^3.
        moduli: Young's modulus per section, Pa.
        coupling_diameters: Coupling OD per section, m. Used only by the
            damping estimator; defaults to 1.5x the rod body OD.
    """

    diameters: np.ndarray
    lengths: np.ndarray
    densities: Optional[np.ndarray] = None
    moduli: Optional[np.ndarray] = None
    coupling_diameters: Optional[np.ndarray] = None

    def __post_init__(self) -> None:
        self.diameters = np.asarray(self.diameters, dtype=np.float64)
        self.lengths = np.asarray(self.lengths, dtype=np.float64)
        n = len(self.diameters)
        if len(self.lengths) != n:
            raise ValueError(
                f"rod diameters ({n}) and lengths ({len(self.lengths)}) "
                "must have the same number of sections"
            )
        if n == 0:
            raise ValueError("rod string must have at least one section")
        if np.any(self.diameters <= 0) or np.any(self.lengths <= 0):
            raise ValueError("rod diameters and lengths must all be positive")
        if not (np.isfinite(self.diameters).all() and np.isfinite(self.lengths).all()):
            raise ValueError("rod diameters and lengths must all be finite")

        if self.densities is None:
            self.densities = np.full(n, STEEL_DENSITY_KG_M3)
        if self.moduli is None:
            self.moduli = np.full(n, STEEL_MODULUS_PA)
        if self.coupling_diameters is None:
            self.coupling_diameters = self.diameters * 1.5
        self.densities = np.asarray(self.densities, dtype=np.float64)
        self.moduli = np.asarray(self.moduli, dtype=np.float64)
        self.coupling_diameters = np.asarray(
            self.coupling_diameters, dtype=np.float64
        )
        for name in ("densities", "moduli", "coupling_diameters"):
            values = getattr(self, name)
            if values.shape != (n,):
                raise ValueError(f"rod {name} must have one value per section ({n})")
            if not (np.isfinite(values).all() and (values > 0).all()):
                raise ValueError(f"rod {name} must all be finite and positive")

    @property
    def total_length(self) -> float:
        """Total rod string length, m."""
        return float(np.sum(self.lengths))

    @property
    def areas(self) -> np.ndarray:
        """Cross-sectional area per section, m^2."""
        return np.pi * (self.diameters / 2.0) ** 2


@dataclass
class Survey:
    """Wellbore trajectory, used for deviated-well friction terms.

    A vertical well contributes no Coulomb friction and no curvature terms, so
    :meth:`vertical` is the correct default when no survey is available.
    """

    measured_depth: np.ndarray
    inclination: np.ndarray
    azimuth: np.ndarray
    inclination_gradient: Optional[np.ndarray] = None
    azimuth_gradient: Optional[np.ndarray] = None

    @classmethod
    def vertical(cls, total_length: float) -> "Survey":
        """Build a trivial vertical survey spanning the rod string."""
        md = np.array([0.0, total_length], dtype=np.float64)
        zeros = np.zeros(2, dtype=np.float64)
        return cls(
            measured_depth=md,
            inclination=zeros.copy(),
            azimuth=zeros.copy(),
            inclination_gradient=zeros.copy(),
            azimuth_gradient=zeros.copy(),
        )

    def __post_init__(self) -> None:
        self.measured_depth = np.asarray(self.measured_depth, dtype=np.float64)
        self.inclination = np.asarray(self.inclination, dtype=np.float64)
        self.azimuth = np.asarray(self.azimuth, dtype=np.float64)
        if self.inclination_gradient is None:
            self.inclination_gradient = np.gradient(
                self.inclination, self.measured_depth
            )
        if self.azimuth_gradient is None:
            self.azimuth_gradient = np.gradient(np.unwrap(self.azimuth), self.measured_depth)
        self.inclination_gradient = np.asarray(
            self.inclination_gradient, dtype=np.float64
        )
        self.azimuth_gradient = np.asarray(self.azimuth_gradient, dtype=np.float64)

    def phi(self, s: np.ndarray) -> np.ndarray:
        """Inclination angle at measured depth ``s``, radians."""
        return np.interp(s, self.measured_depth, self.inclination)

    def d_phi(self, s: np.ndarray) -> np.ndarray:
        """Inclination gradient at measured depth ``s``."""
        return np.interp(s, self.measured_depth, self.inclination_gradient)

    def d_psi(self, s: np.ndarray) -> np.ndarray:
        """Azimuth gradient at measured depth ``s``."""
        return np.interp(s, self.measured_depth, self.azimuth_gradient)


# ---------------------------------------------------------------------------
# Derived simulation state
# ---------------------------------------------------------------------------
@dataclass
class Simulation:
    """Grid and physical arrays derived from the inputs. All SI."""

    u: np.ndarray = field(default_factory=lambda: np.empty(0))
    f: np.ndarray = field(default_factory=lambda: np.empty(0))
    taper_lengths: np.ndarray = field(default_factory=lambda: np.empty(0))
    n_tap: int = 0
    rod_length: float = 0.0
    areas: np.ndarray = field(default_factory=lambda: np.empty(0))
    rho_a: np.ndarray = field(default_factory=lambda: np.empty(0))
    buoyant_rho_a: np.ndarray = field(default_factory=lambda: np.empty(0))
    moduli: np.ndarray = field(default_factory=lambda: np.empty(0))
    damping: np.ndarray = field(default_factory=lambda: np.empty(0))
    densities: np.ndarray = field(default_factory=lambda: np.empty(0))
    wave_speed: np.ndarray = field(default_factory=lambda: np.empty(0))
    volume: float = 0.0
    weight: float = 0.0
    buoyant_weight: float = 0.0
    gravity: float = GRAVITY_M_S2
    friction: float = 0.0
    n_x: int = DEFAULT_NUM_NODES
    n_t: int = 0
    period: float = 0.0
    dt: float = 0.0
    dx: float = 0.0
    x: np.ndarray = field(default_factory=lambda: np.empty(0))
    t: np.ndarray = field(default_factory=lambda: np.empty(0))
    up_dn: int = 0
    dn_up: int = 0
    boundary: np.ndarray = field(default_factory=lambda: np.empty(0))
    cumulative_buoyant: np.ndarray = field(default_factory=lambda: np.empty(0))
    interfaces: np.ndarray = field(default_factory=lambda: np.empty(0, dtype=int))


@dataclass
class Coefficients:
    """Space-time coefficient matrices, each shaped ``(n_x, n_t)``."""

    wave_speed: np.ndarray = field(default_factory=lambda: np.empty(0))
    moduli: np.ndarray = field(default_factory=lambda: np.empty(0))
    areas: np.ndarray = field(default_factory=lambda: np.empty(0))
    rho_a: np.ndarray = field(default_factory=lambda: np.empty(0))
    buoyant_rho_a: np.ndarray = field(default_factory=lambda: np.empty(0))
    damping: np.ndarray = field(default_factory=lambda: np.empty(0))
    phi: np.ndarray = field(default_factory=lambda: np.empty(0))
    d_phi: np.ndarray = field(default_factory=lambda: np.empty(0))
    d_psi: np.ndarray = field(default_factory=lambda: np.empty(0))


def _section_cuts(taper_lengths: np.ndarray) -> np.ndarray:
    """Cumulative section boundaries along the string, starting at zero."""
    cuts = np.zeros(len(taper_lengths) + 1, dtype=np.float64)
    cuts[1:] = np.cumsum(taper_lengths)
    return cuts


def max_stable_intervals(
    rods: RodString,
    strokes_per_minute: float,
    n_nodes: int = DEFAULT_NUM_NODES,
) -> int:
    """Largest number of card intervals per stroke the depth march can carry.

    Stability of the march (derived here; SPE 18189 states no limit). Without
    damping, one step of :func:`_march` inside a taper is

        u[i+1, j] = 2 u[i, j] - u[i-1, j] + r^2 (u[i, j+1] - 2 u[i, j] + u[i, j-1]),
        r^2 = (rho A / EA) (dx / dt)^2 = (dx / (c dt))^2,   c = sqrt(E / rho).

    A periodic mode ``exp(i theta j)`` grows by ``g`` per depth step, where
    ``g + 1/g = 2 - 4 r^2 sin^2(theta / 2)``; ``|g| = 1`` for every ``theta``
    only when ``r <= 1``. This is the Courant-Friedrichs-Lewy condition
    (Courant, Friedrichs and Lewy, Math. Ann. 100, 1928) with depth as the
    marching axis: the time step must be no shorter than the time a stress
    wave takes to cross one depth cell, ``dt >= dx / c``, in every taper, so
    the slowest taper governs. Above the limit the shortest-period content
    grows by up to ``|g|^(n_nodes - 2)`` over the march to the pump; the
    result can stay finite and so pass a finite-value check. The upward march
    in ``card_generators`` is the algebraic inverse on the same grid
    (``g -> 1/g``) and has the same limit. The bound is a frozen-coefficient
    analysis of the undamped stencil within each taper; the damping term and
    the mixed coefficients of taper-interface rows are not part of it.

    Args:
        rods: The tapered rod string.
        strokes_per_minute: Pumping speed; one stroke is ``60 / spm`` s.
        n_nodes: Spatial nodes down the string, as passed to
            :func:`build_simulation`.

    Returns:
        ``floor(T c_min / dx)`` with ``T`` the stroke period and
        ``dx = L / (n_nodes - 1)``. A card with ``N + 1`` samples has ``N``
        intervals and is stable when ``N`` does not exceed this value.

    Raises:
        ValueError: If the speed is not finite and positive or ``n_nodes`` is
            not an integer of at least 2.
    """
    if not np.isfinite(strokes_per_minute) or strokes_per_minute <= 0:
        raise ValueError(
            f"strokes_per_minute must be finite and positive; got {strokes_per_minute}"
        )
    if (
        isinstance(n_nodes, bool)
        or not isinstance(n_nodes, (int, np.integer))
        or n_nodes < 2
    ):
        raise ValueError(f"n_nodes must be an integer of at least 2; got {n_nodes}")
    period = 60.0 / strokes_per_minute
    dx = rods.total_length / (n_nodes - 1)
    slowest = float(np.min(np.sqrt(rods.moduli / rods.densities)))
    return int(np.floor(period * slowest / dx))


def stroke_turns(position: np.ndarray) -> tuple[int, int]:
    """Top and bottom indices on a closed card, excluding the duplicate end."""
    position = finite_values("position", position)
    if position.ndim != 1 or len(position) < MIN_CARD_SAMPLES:
        raise ValueError("position must be a one-dimensional stroke with a closing sample")
    cycle = position[:-1]

    def midpoint(value):
        indices = np.flatnonzero(cycle == value)
        # Cut the circle at the largest gap between tied samples. A flat
        # reversal at n-1, 0, 1 then has its midpoint at zero.
        gaps = np.diff(indices, append=indices[0] + len(cycle))
        start = indices[(np.argmax(gaps) + 1) % len(indices)]
        return int((start + (len(cycle) - gaps.max()) // 2) % len(cycle))

    return midpoint(cycle.max()), midpoint(cycle.min())


def build_simulation(
    position: np.ndarray,
    load: np.ndarray,
    rods: RodString,
    strokes_per_minute: float,
    fluid_density: float = WATER_DENSITY_KG_M3,
    damping: Optional[np.ndarray] = None,
    friction_coefficient: float = 0.0,
    n_nodes: int = DEFAULT_NUM_NODES,
    gravity: float = GRAVITY_M_S2,
) -> Simulation:
    """Assemble the simulation grid from surface measurements and rod data.

    Supply paired finite real vectors, positive speed, density and gravity,
    nonnegative friction and damping, and at least two integer grid nodes.

    Args:
        position: Surface position, m. Sign convention is handled here: the
            solver marches with *up* as the positive direction, so the incoming
            conventional (positive-up-from-bottom) card is negated internally.
        load: Surface load, N.
        rods: The tapered rod string.
        strokes_per_minute: Pumping speed.
        fluid_density: Produced fluid density in the tubing, kg/m^3.
        damping: Damping coefficients, length ``2 * n_sections`` (upstroke
            first, then downstroke). If omitted, zeros are used and the caller
            is expected to supply an estimate.
        friction_coefficient: Coulomb friction coefficient for deviated wells.
        n_nodes: Number of spatial nodes down the string.
        gravity: Gravitational acceleration, m/s^2.

    Note:
        There is deliberately no ``include_gravity`` argument here. The
        boundary is now datum-invariant — the vertical buoyant weight is
        always removed at the polished rod — so nothing this function builds
        depends on whether the kernel's gravity terms are muted. Muting stays
        where it is actually applied, on :class:`EverittJenningsSolver`.

    Returns:
        A populated :class:`Simulation`.

    Raises:
        ValueError: If the card arrays disagree in length, the speed is
            non-positive, or the card has more intervals per stroke than
            :func:`max_stable_intervals` allows for this string and grid.
    """
    position = finite_values("position", position)
    load = finite_values("load", load)
    if position.ndim != 1 or load.ndim != 1:
        raise ValueError("position and load must be one-dimensional")
    if len(position) != len(load):
        raise ValueError(
            f"position ({len(position)}) and load ({len(load)}) must have "
            "the same number of samples"
        )
    if len(position) < MIN_CARD_SAMPLES:
        raise ValueError(
            f"card needs at least {MIN_CARD_SAMPLES} samples to march; got {len(position)}"
        )
    strokes_per_minute = positive("strokes_per_minute", strokes_per_minute)
    fluid_density = positive("fluid_density", fluid_density)
    gravity = positive("gravity", gravity)
    friction_coefficient = non_negative("friction_coefficient", friction_coefficient)
    positive("n_nodes", n_nodes)
    if not isinstance(n_nodes, (int, np.integer)) or n_nodes < 2:
        raise ValueError("n_nodes must be an integer of at least 2")
    n_nodes = int(n_nodes)

    sim = Simulation()
    # Up is the positive marching direction, so negate the conventional card.
    sim.u = -position.copy()
    sim.f = load.copy()
    sim.gravity = gravity
    sim.friction = friction_coefficient

    sim.taper_lengths = rods.lengths
    sim.n_tap = len(rods.lengths)
    sim.rod_length = rods.total_length
    sim.areas = rods.areas
    sim.densities = rods.densities
    sim.moduli = rods.moduli
    sim.rho_a = rods.densities * rods.areas
    sim.buoyant_rho_a = (rods.densities - fluid_density) * rods.areas
    sim.damping = (
        np.zeros(2 * sim.n_tap, dtype=np.float64)
        if damping is None
        else non_negative_values("damping", damping)
    )
    if sim.damping.shape != (2 * sim.n_tap,):
        raise ValueError("damping needs one value per stroke and section")

    sim.volume = float(np.sum(sim.taper_lengths * sim.areas))
    sim.weight = float(np.sum(sim.rho_a * sim.taper_lengths))
    sim.buoyant_weight = (sim.weight - sim.volume * fluid_density) * gravity
    sim.wave_speed = np.sqrt(sim.moduli / sim.densities)

    sim.n_x = n_nodes
    sim.n_t = len(sim.f)
    sim.period = 60.0 / strokes_per_minute
    sim.t = np.linspace(0.0, sim.period, sim.n_t)
    sim.dt = sim.t[1] - sim.t[0]
    sim.x = np.linspace(0.0, sim.rod_length, sim.n_x)
    sim.dx = sim.x[1] - sim.x[0]

    # Refuse a sampling the depth march cannot carry (see max_stable_intervals)
    # before anything is marched.
    intervals = sim.n_t - 1
    limit = max_stable_intervals(rods, strokes_per_minute, n_nodes)
    if intervals > limit:
        crossing = sim.dx / float(np.min(sim.wave_speed))
        raise ValueError(
            f"card sampling is too fine for this rod string: {intervals} "
            f"intervals per stroke at {strokes_per_minute:g} strokes/min give a "
            f"{sim.dt * 1e3:.5g} ms time step, shorter than the "
            f"{crossing * 1e3:.5g} ms a stress wave takes to cross one of the "
            f"{n_nodes - 1} depth cells in the slowest taper (Courant number "
            f"{crossing / sim.dt:.6g} > 1). The depth march is unstable above "
            f"this limit. Resample the card to at most {limit} intervals per "
            "stroke, or use more depth nodes."
        )

    # Exact buoyant weight remaining below every node. Integrating section
    # overlap avoids counting a full terminal grid cell at the pump.
    cuts = _section_cuts(sim.taper_lengths)
    sim.cumulative_buoyant = np.zeros(sim.n_x, dtype=np.float64)
    for i in range(len(cuts) - 1):
        remaining_length = np.clip(
            cuts[i + 1] - np.maximum(sim.x, cuts[i]),
            0.0,
            sim.taper_lengths[i],
        )
        sim.cumulative_buoyant += (
            sim.buoyant_rho_a[i] * gravity * remaining_length
        )

    sim.up_dn, sim.dn_up = stroke_turns(position)

    # Boundary forcing at the polished rod.
    #
    # The vertical buoyant rod weight is always removed here. When gravity is
    # active the marching kernel carries only the deviation from that vertical
    # datum, g * (cos(phi) - 1), plus normal contact. This keeps the datum
    # invariant instead of moving the full string weight between the boundary
    # and a grid-dependent distributed quadrature.
    sim.boundary = sim.f - sim.buoyant_weight
    return sim


def build_coefficients(sim: Simulation, survey: Survey) -> Coefficients:
    """Expand per-section and per-depth properties onto the (space, time) grid."""
    n_x, n_t = sim.n_x, sim.n_t
    coeff = Coefficients()
    cuts = _section_cuts(sim.taper_lengths)

    for name, values in (
        ("wave_speed", sim.wave_speed),
        ("moduli", sim.moduli),
        ("areas", sim.areas),
        ("rho_a", sim.rho_a),
        ("buoyant_rho_a", sim.buoyant_rho_a),
    ):
        matrix = np.full((n_x, n_t), np.nan, dtype=np.float64)
        for i in range(len(cuts) - 1):
            mask = (cuts[i] <= sim.x) & (sim.x <= cuts[i + 1])
            matrix[mask, :] = values[i]
        setattr(coeff, name, matrix)

    # The upstroke runs from bottom to top, possibly across the time origin.
    elapsed = (np.arange(n_t) - sim.dn_up) % (n_t - 1)
    up = elapsed < (sim.up_dn - sim.dn_up) % (n_t - 1)
    damping = np.reshape(sim.damping, (2, sim.n_tap)).T
    coeff.damping = np.empty((n_x, n_t), dtype=np.float64)
    for i in range(len(cuts) - 1):
        lo = np.searchsorted(sim.x, cuts[i])
        hi = np.searchsorted(sim.x, cuts[i + 1], side="right")
        coeff.damping[lo:hi] = np.where(up, damping[i, 0], damping[i, 1])

    phi = survey.phi(sim.x)
    d_phi = survey.d_phi(sim.x)
    d_psi = survey.d_psi(sim.x)
    coeff.phi = np.repeat(phi[:, None], n_t, axis=1)
    coeff.d_phi = np.repeat(d_phi[:, None], n_t, axis=1)
    coeff.d_psi = np.repeat(d_psi[:, None], n_t, axis=1)
    return coeff


def initial_matrix(sim: Simulation, coeff: Coefficients) -> np.ndarray:
    """Seed the displacement matrix with the two surface boundary rows.

    Row 0 is the measured surface position. Row 1 follows from the measured
    load through Hooke's law, which is what couples the load record into a
    solution otherwise written entirely in displacement.
    """
    solution = np.empty((sim.n_x, sim.n_t), dtype=np.float64)
    solution[0, :] = sim.u
    ea_dx = coeff.moduli[0, :] * coeff.areas[0, :] / sim.dx
    solution[1, :] = solution[0, :] + sim.boundary / ea_dx
    return solution


@_njit(cache=True)
def _normal_force_per_length(
    rho_a, gravity, phi, d_phi, d_psi, axial_force
):
    """Return borehole normal load per measured length, N/m."""
    gravity_normal = rho_a * gravity * np.sin(phi)
    curvature_normal = axial_force * d_phi
    azimuth_normal = axial_force * d_psi * np.sin(phi)
    return np.sqrt(
        (curvature_normal - gravity_normal) ** 2 + azimuth_normal ** 2
    )


@_njit(cache=True)
def _march(
    u, n_x, n_t, dt, dx, lam, rho_a, buoyant_rho_a,
    remaining_buoyant, g, c, e_mod, area, phi, d_phi, d_psi, muteg,
):
    """March the damped wave equation down the rod string.

    Explicit in space: each new row ``i+1`` is built from rows ``i`` and
    ``i-1`` across all time steps. Time is treated as periodic so that the
    stroke closes on itself.
    """
    for i in range(1, n_x - 1):
        # All time steps 0 .. n_t - 2 at once: row i + 1 reads only rows i and
        # i - 1. The step before time 0 is n_t - 2, because the last sample
        # repeats the first.
        row = u[i, : n_t - 1]
        above = u[i - 1, : n_t - 1]
        after = u[i, 1:]
        before = np.empty(n_t - 1, dtype=np.float64)
        before[0] = u[i, n_t - 2]
        before[1:] = u[i, : n_t - 2]

        ea = e_mod[i, : n_t - 1] * area[i, : n_t - 1]
        ea_plus = (e_mod[i + 1, : n_t - 1] * area[i + 1, : n_t - 1] + ea) / 2.0
        ea_minus = (e_mod[i - 1, : n_t - 1] * area[i - 1, : n_t - 1] + ea) / 2.0
        rho_a_i = rho_a[i, : n_t - 1]
        buoyant_rho_a_i = buoyant_rho_a[i, : n_t - 1]
        rho_a_c = rho_a_i * c[i, : n_t - 1]
        phi_i = phi[i, : n_t - 1]

        # Direction of travel, for Coulomb friction.
        delta = after - row
        sign = np.where(delta > 0, 1.0, np.where(delta < 0, -1.0, 0.0))

        c1 = (rho_a_i / ea_plus) * (dx / dt) ** 2
        c2 = (rho_a_c / ea_plus) * dx ** 2 / dt
        c3 = (lam * sign / ea_plus) * dx ** 2
        c4 = (buoyant_rho_a_i / ea_plus) * dx ** 2

        reduced_axial_force = ea_minus * (row - above) / dx
        axial_force = reduced_axial_force + remaining_buoyant[i]
        q_n = _normal_force_per_length(
            buoyant_rho_a_i,
            g,
            phi_i,
            d_phi[i, : n_t - 1],
            d_psi[i, : n_t - 1],
            axial_force,
        )

        u[i + 1, : n_t - 1] = (
            row
            + (ea_minus / ea_plus) * row
            - (ea_minus / ea_plus) * above
            + c1 * (after - 2 * row + before)
            + c2 * (after - before) / 2.0
            + c3 * q_n * muteg
            - c4 * g * (np.cos(phi_i) - 1.0) * muteg
        )
        u[i + 1, n_t - 1] = u[i + 1, 0]

    # Use the same interface EA as the march and the same strain stencil
    # throughout the cycle, including the first and closing samples.
    ea_end = (e_mod[-1] * area[-1] + e_mod[-2] * area[-2]) / 2
    load = (ea_end / dx) * (u[-1] - u[-2])
    load[-1] = load[0]

    # Back to the conventional positive-up sign.
    downhole_position = -u[n_x - 1, :]
    return u, downhole_position, load


def _full_load(u: np.ndarray, moduli: np.ndarray, areas: np.ndarray, dx: float) -> np.ndarray:
    """Load at every node from the displacement gradient, ``F = EA du/dx``."""
    full = np.empty_like(u)
    full[0] = 0.0
    for i in range(1, u.shape[0]):
        ea = (moduli[i] * areas[i] + moduli[i - 1] * areas[i - 1]) / 2
        full[i] = (ea / dx) * (u[i] - u[i - 1])
    return full


@dataclass
class DownholeCard:
    """Result of a surface-to-downhole conversion. SI units."""

    position: np.ndarray
    load: np.ndarray
    full_position: Optional[np.ndarray] = None
    full_load: Optional[np.ndarray] = None
    simulation: Optional[Simulation] = None
    solver_flags: list[str] = field(default_factory=list)
    max_inclination_deg: Optional[float] = None
    # Unfiltered F = EA du/dx, with the same backward strain stencil at
    # every cyclic sample. See _full_load and the forward-model boundary in
    # card_generators.py.
    diagnostic_load: Optional[np.ndarray] = None

    @property
    def stroke(self) -> float:
        """Net plunger travel, m."""
        return float(np.max(self.position) - np.min(self.position))

    @property
    def load_range(self) -> float:
        """Peak-to-minimum downhole load, N."""
        return float(np.max(self.load) - np.min(self.load))


class EverittJenningsSolver:
    """Space-marching finite-difference surface-to-downhole card solver.

    Args:
        n_nodes: Spatial nodes down the rod string. More nodes resolve taper
            interfaces better but amplify high-frequency noise.
        viscosity: Produced-fluid dynamic viscosity in Pa-s, used to estimate
            damping when no explicit coefficients are supplied.
        friction_coefficient: Coulomb friction coefficient (deviated wells).
        include_gravity: When True the marching kernel carries the along-hole
            weight deficit and the Coulomb-friction contact term. The vertical
            buoyant weight is pre-subtracted at the surface boundary either
            way, so the datum does not move and a vertical well is bit-for-bit
            identical with this flag on or off.

            It defaults to False, which for a vertical well is not an
            approximation but the identical answer. On a deviated well it is
            an abstention: as of dm#1894 enabling it moves the one deviated
            reference well from 0.53% to 6.44% load nRMSE against its vendor
            downhole card, and the available data cannot say whether the
            solver got worse or the vendor's own pipeline was deviation-blind.
            Do not flip this default until a reference computed from a survey
            (or a measured downhole card, dm#1898) settles that question.
        smooth_window: Savitzky-Golay window for the downhole load. Space
            marching amplifies measurement noise, so some smoothing is
            required; set to 0 to disable.
        smooth_order: Savitzky-Golay polynomial order.
        remove_interface_jumps: Average out the load discontinuities that
            appear at taper interfaces where area and modulus step.
    """

    def __init__(
        self,
        n_nodes: int = DEFAULT_NUM_NODES,
        viscosity: float = 0.01,
        friction_coefficient: float = 0.0,
        include_gravity: bool = False,
        smooth_window: int = DEFAULT_SAVGOL_WINDOW,
        smooth_order: int = DEFAULT_SAVGOL_ORDER,
        remove_interface_jumps: bool = True,
    ):
        self.n_nodes = n_nodes
        self.viscosity = viscosity
        self.friction_coefficient = friction_coefficient
        self.include_gravity = include_gravity
        self.smooth_window = smooth_window
        self.smooth_order = smooth_order
        self.remove_interface_jumps = remove_interface_jumps

    def solve(
        self,
        position: np.ndarray,
        load: np.ndarray,
        rods: RodString,
        strokes_per_minute: float,
        pump_diameter: float,
        tubing_id: float,
        fluid_density: float = WATER_DENSITY_KG_M3,
        survey: Optional[Survey] = None,
        damping: Optional[np.ndarray] = None,
    ) -> DownholeCard:
        """Convert a surface card to a downhole pump card.

        Use finite paired vectors, positive speed, diameters and fluid
        density, and optional nonnegative damping per stroke and section.

        Args:
            position: Surface position, m (conventional positive-up sense).
            load: Surface load, N.
            rods: Tapered rod string, top section first.
            strokes_per_minute: Pumping speed.
            pump_diameter: Pump bore, m.
            tubing_id: Tubing inner diameter, m.
            fluid_density: Produced fluid density, kg/m^3.
            survey: Wellbore trajectory. Defaults to vertical.
            damping: Explicit damping coefficients, length ``2 * n_sections``.
                When omitted they are estimated from the annular geometry.

        Returns:
            The downhole card, plus the full displacement and load fields.
        """
        pump_diameter = positive("pump_diameter", pump_diameter)
        tubing_id = positive("tubing_id", tubing_id)
        if survey is None:
            survey = Survey.vertical(rods.total_length)

        if damping is None:
            damping = estimate_damping_profile(
                rod_diameters=rods.diameters,
                coupling_diameters=rods.coupling_diameters,
                taper_lengths=rods.lengths,
                rod_densities=rods.densities,
                pump_diameter=pump_diameter,
                tubing_id=tubing_id,
                viscosity=self.viscosity,
            )

        sim = build_simulation(
            position=position,
            load=load,
            rods=rods,
            strokes_per_minute=strokes_per_minute,
            fluid_density=fluid_density,
            damping=damping,
            friction_coefficient=self.friction_coefficient,
            n_nodes=self.n_nodes,
        )
        coeff = build_coefficients(sim, survey)
        u = initial_matrix(sim, coeff)

        muteg = 1.0 if self.include_gravity else 0.0
        u, dh_position, dh_load = _march(
            u, sim.n_x, sim.n_t, sim.dt, sim.dx, sim.friction,
            coeff.rho_a, coeff.buoyant_rho_a, sim.cumulative_buoyant,
            sim.gravity, coeff.damping, coeff.moduli, coeff.areas, coeff.phi,
            coeff.d_phi, coeff.d_psi, muteg,
        )

        # Training uses unsmoothed pump cards. Polynomial filtering removes
        # their diagnostic detail (SciPy savgol_filter API, Parameters:
        # window_length/polyorder). Preserve strain before that operation.
        # F = EA*strain: OpenStax University Physics vol. 1 (2016), sec. 12.3,
        # eqs. 12.34-12.36; see the linked source in the package README.
        diagnostic_load = dh_load.copy()

        if self.smooth_window and self.smooth_window > self.smooth_order:
            window = min(self.smooth_window, len(dh_load))
            if window % 2 == 0:
                window -= 1
            if window > self.smooth_order:
                # Anchor the filter endpoints at bottom dead centre on a closed cycle.
                start = sim.dn_up
                ordered = np.roll(dh_load[:-1], -start)
                filtered = savgol_filter(np.append(ordered, ordered[0]), window, self.smooth_order)
                dh_load[:-1] = np.roll(filtered[:-1], start)

        # Close the loop: one stroke must return to where it began.
        dh_load[sim.n_t - 1] = dh_load[0]
        dh_position[sim.n_t - 1] = dh_position[0]

        # Roundoff across the two marches can separate tied peak samples by
        # one representable value and move the detected reversal by a step.
        top = dh_position.max()
        dh_position[dh_position == np.nextafter(top, -np.inf)] = top
        full_position = -u
        full_position[-1] = dh_position
        full_load = _full_load(u, coeff.moduli, coeff.areas, sim.dx)
        full_load = full_load + sim.cumulative_buoyant.reshape(-1, 1)
        full_load[0, :] = sim.f

        # Area and modulus step at taper interfaces, which shows up as a
        # discontinuity in the strain-derived load. Average it out.
        interfaces = np.where(np.abs(np.diff(coeff.areas[:, 0])) > 1e-14)[0] + 1
        sim.interfaces = interfaces
        if self.remove_interface_jumps and len(interfaces) > 0:
            if interfaces[-1] == len(full_load) - 1:
                interfaces[-1] -= 1
            full_load[interfaces, :] = (
                full_load[interfaces - 1, :] + full_load[interfaces + 1, :]
            ) / 2.0

        validate_stroke(position, dh_position, dh_load, "everitt_jennings")
        flags, maximum = deviation_metadata(
            np.rad2deg(survey.inclination), self.include_gravity,
        )

        return DownholeCard(
            position=dh_position,
            load=dh_load,
            full_position=full_position,
            full_load=full_load,
            simulation=sim,
            solver_flags=flags,
            max_inclination_deg=maximum,
            diagnostic_load=diagnostic_load,
        )

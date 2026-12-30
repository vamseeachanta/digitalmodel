"""Low-frequency damping of moored ships and box barges against keel clearance.

Screening model for sway, surge and yaw of a moored hull at the natural period
of its mooring, typically 20 s to 200 s. Three parts are evaluated:

* viscous cross-flow drag, by equivalent linearisation over one cycle;
* the extra term when a current runs along the hull (cross-flow principle);
* waves radiated by the moving hull. Two methods are given, one for a hull
  shorter than or comparable with a long wave (``long_wave_sway``) and one for
  a cross section at any frequency (``section_sway``).

Units are SI: m, s, kg, N. Damping ratios are fractions of critical, where
critical = 2 (M + Ma) omega_n. ``Ma`` must be stated with every ratio.

Not covered: quay walls, banks, soil, spud or pile friction, fender and line
hysteresis, wave drift damping and coupling between modes.
"""
from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import non_negative, positive

G = 9.80665
RHO_SEA = 1025.0


def _positive(**values: float) -> None:
    for name, value in values.items():
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be positive and finite")


@dataclass(frozen=True)
class Hull:
    """Hull and water at rest. ``mass_kg`` is the displacement mass."""

    length_m: float
    beam_m: float
    draft_m: float
    depth_m: float
    mass_kg: float
    rho: float = RHO_SEA

    def __post_init__(self) -> None:
        _positive(length_m=self.length_m, beam_m=self.beam_m, draft_m=self.draft_m,
                  depth_m=self.depth_m, mass_kg=self.mass_kg, rho=self.rho)
        if self.depth_m <= self.draft_m:
            raise ValueError("water depth must exceed draft")

    @property
    def clearance_ratio(self) -> float:
        """Under-keel clearance divided by draft."""
        return (self.depth_m - self.draft_m) / self.draft_m

    @property
    def block_coefficient(self) -> float:
        return self.mass_kg / (self.rho * self.length_m * self.beam_m * self.draft_m)


# --- critical damping and conversion -----------------------------------------

def critical_damping(mass_kg: float, added_mass_kg: float, period_s: float) -> float:
    """2 (M + Ma) omega_n in N s/m (or N m s for inertia arguments)."""
    _positive(mass_kg=mass_kg, period_s=period_s)
    if not mass_kg + added_mass_kg > 0:      # radiation added mass can be negative
        raise ValueError("mass plus added mass must be positive")
    return 2 * (mass_kg + added_mass_kg) * 2 * math.pi / period_s


def natural_period(mass_kg: float, added_mass_kg: float, stiffness: float) -> float:
    _positive(mass_kg=mass_kg, stiffness=stiffness)
    return 2 * math.pi * math.sqrt((mass_kg + added_mass_kg) / stiffness)


# --- viscous cross-flow drag -------------------------------------------------

def crossflow_damping(hull: Hull, cd: float, amplitude_m: float, period_s: float) -> float:
    """Linear sway coefficient of quadratic drag, equal energy per cycle, no current."""
    _positive(cd=cd, amplitude_m=amplitude_m, period_s=period_s)
    speed = 2 * math.pi / period_s * amplitude_m
    return 8 / (3 * math.pi) * 0.5 * hull.rho * cd * hull.length_m * hull.draft_m * speed


def crossflow_damping_with_current(hull: Hull, cd: float, amplitude_m: float, period_s: float,
                                   along_current_m_s: float, points: int = 720) -> float:
    """As ``crossflow_damping`` with a steady current along the hull.

    Cross-flow principle: lateral force = 0.5 rho Cd L T sqrt(Uc^2 + v^2) v.
    For small sway this tends to 0.5 rho Cd L T Uc.
    """
    _positive(cd=cd, amplitude_m=amplitude_m, period_s=period_s)
    along_current_m_s = non_negative("current speed", along_current_m_s)
    if along_current_m_s == 0:
        return crossflow_damping(hull, cd, amplitude_m, period_s)
    # At least four midpoint samples per quadrant for the work integral.
    if not isinstance(points, (int, np.integer)) or points < 16:
        raise ValueError("points must be an integer of at least 16")
    angle = 2 * math.pi * (np.arange(points) + 0.5) / points
    vmax = 2 * math.pi / period_s * amplitude_m
    v = vmax * np.cos(angle)
    work = np.mean(np.hypot(along_current_m_s, v) * v * v)
    return 0.5 * hull.rho * cd * hull.length_m * hull.draft_m * work / np.mean(v * v)


def surge_drag_damping(force_n: float, current_m_s: float) -> float:
    """Slope of a force that grows with speed squared: 2 F / U."""
    _positive(force_n=force_n, current_m_s=current_m_s)
    return 2 * force_n / current_m_s


def yaw_from_sway(sway_damping: float, length_m: float) -> float:
    """Yaw coefficient about midships from uniform sway damping: B L^2 / 12.

    API RP 2SK 5.9 and ISO 19901-7 (8), written for a point a from the bow
    and b from the stern, give the same value with a = b = L/2.
    """
    _positive(sway_damping=sway_damping, length_m=length_m)
    return sway_damping * length_m**2 / 12


# --- radiated long waves -----------------------------------------------------

def blockage(beam_m: float, draft_m: float, depth_m: float) -> float:
    """Blockage length C (m) of a rectangular section, potential flow under the keel.

    The potential jump across the hull for cross flow u is 2 C u. C is the
    under-keel channel, B T / (2 (h - T)), plus the exact end correction of two
    channel steps. No flow separation or friction is included.
    """
    _positive(beam_m=beam_m, draft_m=draft_m, depth_m=depth_m)
    a = (depth_m - draft_m) / depth_m
    if a <= 0:
        raise ValueError("water depth must exceed draft")
    end = ((1 + a * a) / (2 * a) * math.log((1 + a) / (1 - a))
           + math.log((1 - a * a) / (4 * a)))
    return beam_m / 2 * (1 / a - 1) + depth_m / math.pi * end


@dataclass(frozen=True)
class Radiation:
    """Added mass (kg) and damping (N s/m), or added inertia (kg m2) and N m s for yaw."""

    added_mass_kg: float
    damping: float

    def ratio(self, mass_kg: float, period_s: float) -> float:
        """Damping as a fraction of critical, using this result's own added mass."""
        return self.damping / critical_damping(mass_kg, self.added_mass_kg, period_s)


def _long_wave_jump(length_m, k, c, panels, velocity, bank_m, reflection=1.0):
    """Potential jump across a thin barrier moving sideways at ``velocity(x)``."""
    from scipy.special import hankel1

    edges = np.linspace(-length_m / 2, length_m / 2, panels + 1)
    x = 0.5 * (edges[:-1] + edges[1:])
    dx = length_m / panels

    def slope(s):
        return -0.25j * k * hankel1(1, k * np.abs(s)) * np.sign(s)

    s = x[:, None] - x[None, :]
    # Integral of the source kernel over a panel: midpoint off the diagonal,
    # closed form of the logarithm on it.
    kernel = np.empty_like(s, dtype=complex)
    off = ~np.eye(panels, dtype=bool)
    kernel[off] = 0.25j * hankel1(0, k * np.abs(s[off])) * dx
    np.fill_diagonal(kernel, 0.25j * dx * (
        1 + 2j / math.pi * (math.log(k * dx / 4) + np.euler_gamma - 1)))
    normal = slope(x[:, None] - edges[None, :-1]) - slope(x[:, None] - edges[None, 1:])
    normal = normal + k * k * kernel
    if bank_m is not None:                   # vertical reflecting bank: one image line
        r = np.hypot(s, 2 * bank_m)
        g1 = -0.25j * k * hankel1(1, k * r)
        g2 = -0.25j * k * k * (hankel1(0, k * r) - hankel1(1, k * r) / (k * r))
        normal = normal + reflection * (g2 * (2 * bank_m / r)**2 + g1 / r * (s / r)**2) * dx
    # J / (2 C) - u = -V, with u the radiated cross flow at the hull line
    jump = np.linalg.solve(np.eye(panels) / (2 * c) - normal, -velocity(x).astype(complex))
    return x, dx, jump


def _long_wave_setup(hull, period_s, mode, blockage_m, bank_m=None):
    if bank_m is not None and positive("bank_m", bank_m) <= hull.beam_m / 2:
        raise ValueError("bank_m must exceed half the beam")
    _positive(period_s=period_s)
    if mode not in ("sway", "yaw"):
        raise ValueError("mode must be sway or yaw")
    omega = 2 * math.pi / period_s
    k = omega / math.sqrt(G * hull.depth_m)
    if k * hull.depth_m > 0.6:
        raise ValueError("period too short for the long-wave method; use section_sway")
    c = blockage(hull.beam_m, hull.draft_m, hull.depth_m) if blockage_m is None else blockage_m
    return omega, k, c, (np.ones_like if mode == "sway" else lambda x: x)


def long_wave_sway(hull: Hull, period_s: float, panels: int = 120, mode: str = "sway",
                   blockage_m: float | None = None, bank_m: float | None = None,
                   bank_reflection: float = 1.0) -> Radiation:
    """Sway (or yaw) added mass and radiation damping in shallow water of constant depth.

    The hull is a thin barrier of length L that passes flow only under the keel
    (blockage length C). Outside it, linear long waves travel at sqrt(g h).
    Needs k h well below 1 and B much less than L. ``bank_m`` adds a vertical
    reflecting bank at that distance from the hull line; ``bank_reflection``
    below 1 scales the image, for example (h1 - h2) / (h1 + h2) for a step from
    depth h1 to h2 close to the hull. That scaling is approximate. No friction.
    """
    if not 0 <= bank_reflection <= 1:
        raise ValueError("bank_reflection must lie between 0 and 1")
    omega, k, c, velocity = _long_wave_setup(hull, period_s, mode, blockage_m, bank_m)
    x, dx, jump = _long_wave_jump(hull.length_m, k, c, panels, velocity, bank_m, bank_reflection)
    weight = velocity(x)
    # F = -i w rho h J + rho S dV/dt, and F = (i w A - B) V, time factor exp(-i w t)
    force = -1j * omega * hull.rho * hull.depth_m * (jump @ weight) * dx
    own = hull.rho * hull.beam_m * hull.draft_m * (weight @ weight) * dx
    return Radiation(float(force.imag / omega - own), float(-force.real))


def long_wave_radiated_damping(hull: Hull, period_s: float, panels: int = 120, mode: str = "sway",
                               bank_m: float | None = None, directions: int = 720) -> float:
    """The same damping from the energy flux of the far waves; an independent check."""
    omega, k, c, velocity = _long_wave_setup(hull, period_s, mode, None, bank_m)
    x, dx, jump = _long_wave_jump(hull.length_m, k, c, panels, velocity, bank_m)
    theta = 2 * math.pi * (np.arange(directions) + 0.5) / directions
    amp = k * np.sin(theta) / 4 * (np.exp(-1j * k * np.outer(np.cos(theta), x)) @ jump) * dx
    if bank_m is not None:                   # water on the side y < bank only
        amp = np.where(np.sin(theta) < 0, amp * (1 - np.exp(-2j * k * bank_m * np.sin(theta))), 0)
    # phi ~ amp sqrt(2 / (pi k r)); power = 0.5 rho h w k |phi|^2 r dtheta
    power = 0.5 * hull.rho * hull.depth_m * omega * 4 * float(np.mean(np.abs(amp)**2))
    return 2 * power


def long_wave_surge_damping(hull: Hull, period_s: float) -> float:
    """Radiation damping (N s/m) of a box-ended slender hull in surge, open water.

    The bow pushes out and the stern draws in the volume flux B T V; two equal and
    opposite long-wave sources L apart radiate rho w (B T)^2 [1 - J0(k L)] / (2 h).
    Fine ends spread the sources and lower the result.
    """
    from scipy.special import j0

    omega, k, _, _ = _long_wave_setup(hull, period_s, "sway", 1.0)
    return (hull.rho * omega * (hull.beam_m * hull.draft_m)**2
            * (1 - float(j0(k * hull.length_m))) / (2 * hull.depth_m))


# --- radiated waves of a cross section at any frequency ----------------------

def section_sway(beam_m: float, draft_m: float, depth_m: float, period_s: float,
                 rho: float = RHO_SEA, cells_draft: int = 20,
                 cells_wave: int = 40) -> tuple[float, float]:
    """Added mass (kg/m) and damping (N s/m per m) of a rectangular section in sway.

    Finite differences for linear potential flow with a free surface, on the
    half plane y > 0 (sway is odd in y), radiation condition 3 depths or one and
    a half wave lengths from the hull. ``draft_m == depth_m`` gives a
    full-depth piston, which has a closed-form solution.
    """
    from scipy.optimize import brentq
    from scipy.sparse import coo_matrix
    from scipy.sparse.linalg import spsolve

    _positive(beam_m=beam_m, draft_m=draft_m, depth_m=depth_m, period_s=period_s, rho=rho)
    if draft_m > depth_m:
        raise ValueError("draft must not exceed depth")
    omega = 2 * math.pi / period_s
    k0 = omega**2 / G
    k = brentq(lambda q: q * math.tanh(q * depth_m) - k0, 1e-9, 10 * k0 + 10 / depth_m)
    wave = 2 * math.pi / k
    nz = max(cells_draft, round(cells_draft * depth_m / draft_m))
    dz = depth_m / nz
    nt = round(draft_m / dz)
    dy = min(wave / cells_wave, 2 * dz)
    nb = max(4, round(beam_m / 2 / dy))
    dy = beam_m / 2 / nb
    ny = nb + math.ceil(max(3 * depth_m, 1.5 * wave) / dy)
    # cell centres; j counts from the surface down, i outward from the centre line
    index = -np.ones((ny, nz), dtype=int)
    fluid = np.ones((ny, nz), dtype=bool)
    fluid[:nb, :nt] = False
    index[fluid] = np.arange(fluid.sum())
    n = int(fluid.sum())
    row, col, val = [], [], []
    rhs = np.zeros(n, dtype=complex)
    ry, rz = dz / dy, dy / dz

    def link(p, q, w):
        row.extend((p, p, q, q))
        col.extend((p, q, q, p))
        val.extend((-w, w, -w, w))

    def diagonal(p, w):
        row.append(p)
        col.append(p)
        val.append(w)

    for i in range(ny):
        for j in range(nz):
            p = index[i, j]
            if p < 0:
                continue
            if i + 1 < ny and index[i + 1, j] >= 0:
                link(p, index[i + 1, j], ry)
            if j + 1 < nz and index[i, j + 1] >= 0:
                link(p, index[i, j + 1], rz)
            if i == 0:                       # centre line: phi = 0
                diagonal(p, -2 * ry)
            if i == ny - 1:                  # outgoing wave: dphi/dy = i k phi
                diagonal(p, 1j * k * dz / (1 - 0.5j * k * dy))
            if j == 0:                       # free surface: dphi/dz = k0 phi
                diagonal(p, k0 * dy / (1 - 0.5 * k0 * dz))
            if i == nb and j < nt:           # hull side moving at unit speed
                rhs[p] += dz
    phi = spsolve(coo_matrix((val, (row, col)), shape=(n, n)).tocsc(), rhs)
    # surface value extrapolated half a cell to the wall, where dphi/dy = 1
    wall = phi[index[nb, :nt]] - 0.5 * dy
    # p = i w rho phi; force on both sides is -2 integral p dz = (i w A - B)
    force = -2j * omega * rho * wall.sum() * dz
    return float(force.imag / omega), float(-force.real)


def piston_damping(depth_m: float, period_s: float, rho: float = RHO_SEA) -> float:
    """Closed-form radiation damping per metre of a full-depth piston, both sides."""
    from scipy.optimize import brentq

    omega = 2 * math.pi / period_s
    k0 = omega**2 / G
    k = brentq(lambda q: q * math.tanh(q * depth_m) - k0, 1e-9, 10 * k0 + 10 / depth_m)
    kh = k * depth_m
    return 2 * rho * omega * 4 * math.sinh(kh)**2 / (k * k * (math.sinh(2 * kh) + 2 * kh))

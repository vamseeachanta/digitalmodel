"""Plane static beam solver for a pipe on a stinger, in the water and on the seabed.

Corotational Euler-Bernoulli elements (large rotation, small strain) with a
nonlinear moment-curvature relation, frictionless penalty contact and a
damped Newton iteration on the total potential energy. Axes: x forward from
the stinger start, y up from the pipe centreline on the seabed.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np
from scipy.linalg import LinAlgError, solveh_banded

from digitalmodel.installation.pipelay.ils.section import PipeSection

_GAUSS = 0.5 + np.array([-0.5, 0.5]) / np.sqrt(3)
_BAND = 5
NOSE_RADIUS_M = 4.0  # rounded end of a continuous stinger
ROLLER_HALF_LENGTH_M = 1.0  # a roller box supports the pipe over about 1 m


class BeamConvergenceError(RuntimeError):
    """The static solution did not converge; no result is available."""


@dataclass(frozen=True)
class Supports:
    """Firing line (flat), stinger arc and seabed, all frictionless."""

    top_height_m: float
    stinger_radius_m: float
    exit_angle_rad: float
    roller_spacing_m: float | None = None  # None: continuous support
    # A short rigid body stands only L**2/(8R) above the arc, a few millimetres:
    # a softer contact hides part of that height and understates the end strain.
    stinger_stiffness_n_per_m2: float = 2.0e9
    roller_stiffness_n_per_m: float = 5.0e7
    seabed_stiffness_n_per_m2: float = 2.0e5
    water_depth_m: float | None = None  # with emerged_weight: pipe above water is heavier


@dataclass
class BeamMesh:
    """Elements by arc length; ``ei`` > 0 marks a linear (structure) element."""

    s: np.ndarray
    ei: np.ndarray  # 0 for pipe elements
    weight: np.ndarray  # N/m per element
    ea: np.ndarray
    emerged_weight: float = 0.0  # N/m added above the water surface (lost buoyancy)

    @property
    def length(self) -> np.ndarray:
        return np.diff(self.s)


@dataclass
class BeamState:
    x: np.ndarray
    y: np.ndarray
    theta: np.ndarray
    moment_start: np.ndarray  # sagging positive, at each element start
    moment_end: np.ndarray
    axial: np.ndarray
    contact: np.ndarray  # normal force per node, N
    stinger_contact: np.ndarray  # arc or roller only, N
    iterations: int
    residual: float


class StaticBeam:
    """One configuration: mesh, supports and lay tension at the first node."""

    def __init__(self, section: PipeSection, mesh: BeamMesh, supports: Supports,
                 tension_n: float) -> None:
        self.section, self.mesh, self.supports = section, mesh, supports
        self.tension = tension_n
        n = mesh.s.size
        self.n = n
        length = mesh.length
        self.trib = np.zeros(n)
        self.trib[:-1] += length / 2
        self.trib[1:] += length / 2
        self.load = np.zeros(n)
        self.load[:-1] += mesh.weight * length / 2
        self.load[1:] += mesh.weight * length / 2
        base = 3 * np.arange(n - 1)[:, None] + np.arange(6)[None, :]
        rows = np.repeat(base[:, :, None], 6, 2)
        cols = np.repeat(base[:, None, :], 6, 1)
        self._upper = (rows <= cols)
        self._index = ((_BAND + rows - cols) * 3 * n + cols)[self._upper]
        self._dofs = base
        b1 = (-4 + 6 * _GAUSS[None, :]) / length[:, None]
        b2 = (-2 + 6 * _GAUSS[None, :]) / length[:, None]
        self._b1, self._b2, self._w = b1, b2, length[:, None] / 2
        # Node 0: height and slope held by the firing line. Last node: anchored in x.
        self.fixed = np.array([1, 2, 3 * (n - 1)])

    # -- energy, force and stiffness ------------------------------------------------

    def _elements(self, p: np.ndarray, chord: np.ndarray, tangent: bool):
        # ``chord`` holds the element end differences, updated by increments:
        # differences of absolute coordinates lose the digits a rigid body needs.
        q = p[self._dofs]
        dx, dy = chord
        ln = np.hypot(dx, dy)
        c, s = dx / ln, dy / ln
        beta = np.arctan2(dy, dx)
        length = self.mesh.length
        u = ln - length
        axial = self.mesh.ea * u / length
        t1, t2 = q[:, 2] - beta, q[:, 5] - beta
        kappa = self._b1 * t1[:, None] + self._b2 * t2[:, None]
        m, mt, energy = self.section.moment(kappa)
        stiff = self.mesh.ei > 0
        if stiff.any():
            ei = self.mesh.ei[stiff, None]
            m[stiff] = ei * kappa[stiff]
            mt[stiff] = ei
            energy[stiff] = ei * kappa[stiff] ** 2 / 2
        m1 = (m * self._b1 * self._w).sum(1)
        m2 = (m * self._b2 * self._w).sum(1)
        total = float((axial * u / 2).sum() + (energy * self._w).sum())
        zero = np.zeros_like(c)
        r = np.stack([-c, -s, zero, c, s, zero], 1)
        z = np.stack([s, -c, zero, -s, c, zero], 1)
        g1, g2 = -z / ln[:, None], -z / ln[:, None]
        g1 = g1.copy()
        g1[:, 2] += 1
        g2[:, 5] += 1
        force = axial[:, None] * r + m1[:, None] * g1 + m2[:, None] * g2
        if not tangent:
            return total, force, None, (axial, m1, m2)
        k11 = (mt * self._b1**2 * self._w).sum(1)
        k12 = (mt * self._b1 * self._b2 * self._w).sum(1)
        k22 = (mt * self._b2**2 * self._w).sum(1)

        def outer(scale, a, b):
            return (scale[:, None] * a)[:, :, None] * b[:, None, :]

        k = outer(self.mesh.ea / length, r, r) + outer(k11, g1, g1) + outer(k22, g2, g2)
        k += outer(k12, g1, g2) + outer(k12, g2, g1) + outer(axial / ln, z, z)
        k += outer((m1 + m2) / ln**2, r, z) + outer((m1 + m2) / ln**2, z, r)
        return total, force, k, (axial, m1, m2)

    def _roller_share(self, psi: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Share of the roller stiffness along the arc, and its derivative.

        One cosine-squared bump per roller box: a point that slides along the
        support meets no jump.
        """
        sup = self.supports
        half = ROLLER_HALF_LENGTH_M / sup.stinger_radius_m
        step = sup.roller_spacing_m / sup.stinger_radius_m
        last = math.floor(sup.exit_angle_rad / step + 1e-9)
        centre = step * np.clip(np.round(psi / step), 0, last)
        u = np.clip((psi - centre) / half, -1, 1) * math.pi / 2
        inside = np.abs(psi - centre) < half
        return (np.where(inside, np.cos(u) ** 2, 0),
                np.where(inside, -np.sin(2 * u) * math.pi / (2 * half), 0))

    def _gap(self, x: np.ndarray, y: np.ndarray):
        """Distance from the support curve, outward normal and its radius.

        The stinger arc ends in a rounded nose with the same tangent.
        """
        sup = self.supports
        radius, yc = sup.stinger_radius_m, sup.top_height_m - sup.stinger_radius_m
        sin, cos = math.sin(sup.exit_angle_rad), math.cos(sup.exit_angle_rad)
        nose = NOSE_RADIUS_M
        xn, yn = (radius - nose) * sin, yc + (radius - nose) * cos
        past = ((x - xn) * cos - (y - yn) * sin) > 0
        past &= sup.roller_spacing_m is None
        dx, dy = np.where(past, x - xn, x), np.where(past, y - yn, y - yc)
        rad = np.hypot(dx, dy)
        return rad - np.where(past, nose, radius), dx / rad, dy / rad, rad

    def _contacts(self, p: np.ndarray):
        """Energy, force, diagonal 2x2 blocks and node reactions."""
        sup, x, y = self.supports, p[0::3], p[1::3]
        n = self.n
        fx, fy = np.zeros(n), np.zeros(n)
        kxx, kxy, kyy = np.zeros(n), np.zeros(n), np.zeros(n)
        reaction = np.zeros(n)
        energy = 0.0
        # Seabed
        pen = np.minimum(y, 0)
        kb = sup.seabed_stiffness_n_per_m2 * self.trib
        energy += float((kb * pen**2 / 2).sum())
        fy += kb * pen
        kyy += np.where(y < 0, kb, 0)
        reaction -= kb * pen
        # Lost buoyancy above the water surface, ramped over 1 m of height
        if sup.water_depth_m is not None and self.mesh.emerged_weight:
            extra = self.mesh.emerged_weight * self.trib
            up = y - (sup.water_depth_m - 0.5)
            ramp = np.clip(up, 0, 1)
            energy += float((extra * np.where(up > 1, up - 0.5, ramp**2 / 2)).sum())
            fy += extra * ramp
            kyy += np.where((up > 0) & (up < 1), extra, 0)
        # Firing line
        ks = sup.stinger_stiffness_n_per_m2 * self.trib
        deck = x <= 0
        pen = np.where(deck, np.minimum(y - sup.top_height_m, 0), 0)
        energy += float((ks * pen**2 / 2).sum())
        fy += ks * pen
        kyy += np.where(deck & (pen < 0), ks, 0)
        reaction -= ks * pen
        gap, nx, ny, rad = self._gap(x, y)
        k = ks
        if sup.roller_spacing_m is not None:
            ks = sup.roller_stiffness_n_per_m / ROLLER_HALF_LENGTH_M * self.trib
            share, share_slope = self._roller_share(np.arctan2(nx, ny))
            k = ks * share
        near = (~deck) & (gap < 0) & (gap > -rad) & (k > 0)
        g = np.where(near, gap, 0)
        energy += float((k * g**2 / 2).sum())
        fx += k * g * nx
        fy += k * g * ny
        kn, kt = np.where(near, k, 0), k * g / rad
        kxx += kn * nx * nx + kt * ny * ny
        kyy += kn * ny * ny + kt * nx * nx
        kxy += (kn - kt) * nx * ny
        if sup.roller_spacing_m is not None:
            # The stiffness share changes as a point slides along the arc.
            slide = ks * share_slope * g / rad
            fx += slide * g / 2 * ny
            fy -= slide * g / 2 * nx
            kxx += 2 * slide * nx * ny
            kyy -= 2 * slide * nx * ny
            kxy += slide * (ny * ny - nx * nx)
        stinger = -k * g
        return energy, fx, fy, (kxx, kxy, kyy), (reaction + stinger, stinger)

    def _system(self, p: np.ndarray, chord: np.ndarray, tangent: bool):
        e, fe, ke, internal = self._elements(p, chord, tangent)
        ec, fx, fy, blocks, reaction = self._contacts(p)
        energy = e + ec + float(self.load @ p[1::3]) + self.tension * p[0]
        g = np.bincount(self._dofs.ravel(), fe.ravel(), 3 * self.n)
        g[0::3] += fx
        g[1::3] += fy + self.load
        g[0] += self.tension
        scale = float(np.abs(fe[:, :2]).max()) + self.tension
        g[self.fixed] = 0
        if not tangent:
            return energy, g, None, internal, reaction, scale
        size = 3 * self.n
        ab = np.bincount(self._index, ke[self._upper], (_BAND + 1) * size)
        ab = ab.reshape(_BAND + 1, size)
        kxx, kxy, kyy = blocks
        ab[_BAND, 0::3] += kxx
        ab[_BAND, 1::3] += kyy
        ab[_BAND - 1, 1::3] += kxy
        for d in self.fixed:
            for j in range(_BAND + 1):
                if d + j < size:
                    ab[_BAND - j, d + j] = 0
            ab[:, d] = 0
            ab[_BAND, d] = 1.0
        return energy, g, ab, internal, reaction, scale

    # -- solution -------------------------------------------------------------------

    def solve(self, x: np.ndarray, y: np.ndarray, theta: np.ndarray, *,
              tolerance: float = 1e-5, max_iterations: int = 200) -> BeamState:
        """Newton with a Cholesky check, so every step lowers the energy."""
        p = np.empty(3 * self.n)
        p[0::3], p[1::3], p[2::3] = x, y, theta
        p[1], p[2] = self.supports.top_height_m, 0.0
        chord = np.stack([np.diff(p[0::3]), np.diff(p[1::3])])
        shift, residual = 0.0, np.inf
        for iteration in range(max_iterations):
            energy, g, ab, internal, reaction, scale = self._system(p, chord, True)
            residual = float(np.abs(g).max()) / scale
            if residual < tolerance:
                axial, m1, m2 = internal
                return BeamState(p[0::3], p[1::3], p[2::3], -m1, m2, axial, *reaction,
                                 iteration, residual)
            diagonal = np.abs(ab[_BAND])
            while True:
                trial = ab.copy()
                trial[_BAND] += shift * diagonal
                try:
                    step = -solveh_banded(trial, g, check_finite=False)
                    break
                except LinAlgError:
                    shift = max(shift * 10, 1e-8)
                    if shift > 1e6:
                        raise BeamConvergenceError("stiffness matrix is not finite") from None
            shift = 0.0 if shift < 1e-8 else shift / 10
            limit = max(np.abs(step[2::3]).max() / 0.3, np.abs(step[0::3]).max() / 50,
                        np.abs(step[1::3]).max() / 50, 1.0)
            step /= limit
            slope = float(g @ step)
            turn = np.stack([np.diff(step[0::3]), np.diff(step[1::3])])
            factor = 1.0
            for _ in range(30):
                e_new, g_new, *_ = self._system(p + factor * step, chord + factor * turn, False)
                noise = 1e-12 * (abs(energy) + 1)
                if e_new <= energy + 1e-4 * factor * slope + noise and np.isfinite(e_new):
                    break
                factor /= 2
            else:
                shift = max(shift * 10, 1e-6)
            p = p + factor * step
            chord = chord + factor * turn
        raise BeamConvergenceError(
            f"no static equilibrium after {max_iterations} iterations (residual {residual:.2e})")

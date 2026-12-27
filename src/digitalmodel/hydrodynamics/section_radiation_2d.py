"""Two-dimensional radiation coefficients of a hull section (source panel method).

A cross-sectional (strip theory) companion to the viscous roll damping
components in :mod:`digitalmodel.hydrodynamics.roll_damping_components`. It
gives the wave (radiation) part of roll damping and the added roll inertia for
any symmetric or asymmetric section contour in deep water, at zero speed, so
that a prismatic hull can be screened without a 3-D diffraction run.

Method. Frank's close-fit source distribution (W. Frank, "Oscillation of
cylinders in or below the free surface of deep fluids", NSRDC report 2375,
1967), with constant-strength straight panels. The deep-water pulsating source
for time dependence ``exp(-i omega t)``, ``y`` up and fluid in ``y < 0``, is
(Wehausen and Laitone 1960, section 13)

    G = ln r - ln r1 + 2 PV int_0^inf exp(k Y) cos(k X) / (K - k) dk
        - 2 pi i exp(K Y) cos(K X),

with ``X = x - xi``, ``Y = y + eta``, ``K = omega**2 / g``, ``r`` the distance
to the source and ``r1`` the distance to its image above the free surface.
The principal-value integral is evaluated in closed form,

    PV = -Re[exp(K w) E1(K w)] + pi exp(K Y) sin(K |X|),  w = Y + i |X|,

which the tests check against direct quadrature. The ``ln r`` and ``ln r1``
parts are integrated analytically over each panel; the smooth remainder is
integrated by Gauss quadrature.

Outputs per unit length: added mass ``A_ij`` and damping ``B_ij`` for sway (2),
heave (3) and roll (4) about a stated axis, the far-field wave amplitudes, and
the potential-flow slip velocity along the contour. The far-field amplitudes
give an independent energy check, ``B_jj = rho omega (|C+|**2 + |C-|**2) / 2``.
At least four panels are required. A three-panel box can have zero normal
roll velocity at every midpoint. Refine the mesh if ``roll_energy_mismatch``
flags a difference over 1% relative to the roll energy estimate.

Limits. Constant panels; no end effects (strip theory); deep water; zero
speed. Irregular frequencies of the interior problem are not removed: the
first one of a rectangle is near ``K = (pi / B) coth(pi d / B)``; results are
flagged above 80 % of that wavenumber. Thin appendages (bilge keels) are not
modelled; their radiation is negligible at roll frequencies of interest.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Sequence

import numpy as np
from scipy.special import exp1
from shapely.geometry import LineString

from digitalmodel.common import validate

__all__ = [
    "SectionRadiation",
    "SectionRadiationError",
    "first_irregular_wavenumber",
    "pv_wave_integral",
    "solve_section_radiation",
]

STANDARD_GRAVITY = 9.80665
_GAUSS_X, _GAUSS_W = np.polynomial.legendre.leggauss(4)
MODES = ("sway", "heave", "roll")


class SectionRadiationError(ValueError):
    """A contour or frequency the panel method cannot accept."""


def pv_wave_integral(x: float, y: float, wavenumber: float) -> float:
    """``PV int_0^inf exp(k y) cos(k x) / (K - k) dk`` for ``y < 0`` (closed form)."""
    if y >= 0.0:
        raise SectionRadiationError("the wave integral needs y < 0")
    ax = abs(x)
    w = complex(y, ax if ax > 0.0 else 1e-300)
    h = np.exp(wavenumber * w) * exp1(wavenumber * w)
    return float(-h.real + math.pi * math.exp(wavenumber * y) * math.sin(wavenumber * ax))


def first_irregular_wavenumber(beam: float, draft: float) -> float:
    """Lowest irregular wavenumber of a rectangle of ``beam`` and ``draft``.

    The interior Dirichlet eigenvalue ``K = (pi / B) coth(pi d / B)``; used as a
    guide for other sections of similar beam and draught.
    """
    for name, value in (("beam", beam), ("draft", draft)):
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    return math.pi / beam / math.tanh(math.pi * draft / beam)


@dataclass(frozen=True)
class SectionRadiation:
    """Radiation result of one section at one frequency, per unit length.

    ``added_mass`` and ``damping`` are 3 x 3 in the order sway, heave, roll
    (kg/m, kg, kg m; N s/m2, N s/rad and so on, per metre of length).
    ``far_field`` holds the complex amplitudes ``(C+, C-)`` of each mode's
    potential ``C exp(K y) exp(+-i K x)`` per unit body velocity.
    """

    omega: float
    wavenumber: float
    roll_axis: tuple[float, float]
    added_mass: np.ndarray
    damping: np.ndarray
    far_field: np.ndarray
    panel_midpoints: np.ndarray
    panel_lengths: np.ndarray
    potentials: np.ndarray
    flags: tuple[str, ...] = ()
    rho: float = 1025.0
    body_normals: np.ndarray = field(default=None, repr=False)

    def a44(self) -> float:
        return float(self.added_mass[2, 2])

    def b44(self) -> float:
        return float(self.damping[2, 2])

    def energy_damping(self) -> np.ndarray:
        """Diagonal damping from the far-field wave amplitudes (energy check)."""
        return self.rho * self.omega * 0.5 * (np.abs(self.far_field) ** 2).sum(axis=1)

    def slip_velocity(self, mode: str = "roll") -> np.ndarray:
        """Fluid speed along the contour relative to the hull, per unit body velocity.

        Complex amplitude at each panel midpoint: the tangential derivative of
        the potential minus the hull's own tangential velocity. Potential flow
        has no viscous layer, so this is the slip a boundary layer has to
        remove, and its peaks mark where the flow has to turn fastest.
        """
        j = MODES.index(mode)
        phi = self.potentials[:, j]
        mids = self.panel_midpoints
        s = np.concatenate([[0.0], np.cumsum(np.hypot(*np.diff(mids, axis=0).T))])
        dphi = np.gradient(phi, s)
        tangent = np.gradient(mids, s, axis=0)
        tangent /= np.linalg.norm(tangent, axis=1)[:, None]
        if mode == "sway":
            vel = np.tile([1.0, 0.0], (len(mids), 1))
        elif mode == "heave":
            vel = np.tile([0.0, 1.0], (len(mids), 1))
        else:
            x0, y0 = self.roll_axis
            vel = np.column_stack([-(mids[:, 1] - y0), mids[:, 0] - x0])
        return dphi - (vel * tangent).sum(axis=1)


def _check_contour(points: np.ndarray) -> None:
    if points.ndim != 2 or points.shape[1] != 2 or len(points) < 4:
        raise SectionRadiationError("contour needs at least four (x, y) points")
    if not np.all(np.isfinite(points)):
        raise SectionRadiationError("contour points must be finite")
    if np.any(points[:, 1] > 1e-9 * max(1.0, np.abs(points).max())):
        raise SectionRadiationError("contour points must lie at or below the waterline y = 0")
    if abs(points[0, 1]) > 1e-9 or abs(points[-1, 1]) > 1e-9:
        raise SectionRadiationError("contour must start and end on the waterline")
    if points[0, 0] <= points[-1, 0]:
        raise SectionRadiationError(
            "contour must run from the starboard waterline (larger x) to the port waterline"
        )
    if np.any(np.hypot(*np.diff(points, axis=0).T) <= 0.0):
        raise SectionRadiationError("contour has a zero-length panel")
    if not LineString(points).is_simple:
        raise SectionRadiationError("contour panels intersect")
    if len(points) == 4:
        raise SectionRadiationError("three panels cannot resolve the roll mode")


def _log_panel(fx, fy, p1, p2):
    """Integral of ln|z - s| over a panel and its gradient at field points.

    ``fx, fy`` arrays of field points (N,), ``p1, p2`` arrays of panel ends
    (M, 2). Returns arrays (N, M): value, d/dx, d/dy.
    """
    t = p2 - p1
    length = np.hypot(t[:, 0], t[:, 1])
    t = t / length[:, None]
    n = np.column_stack([-t[:, 1], t[:, 0]])
    dx = fx[:, None] - p1[None, :, 0]
    dy = fy[:, None] - p1[None, :, 1]
    u = dx * t[None, :, 0] + dy * t[None, :, 1]
    v = dx * n[None, :, 0] + dy * n[None, :, 1]
    x2 = u
    x1 = u - length[None, :]
    r2sq = x2**2 + v**2
    r1sq = x1**2 + v**2
    with np.errstate(divide="ignore", invalid="ignore"):
        l2 = np.where(r2sq > 0, 0.5 * np.log(r2sq), 0.0)
        l1 = np.where(r1sq > 0, 0.5 * np.log(r1sq), 0.0)
        small = np.abs(v) < 1e-12 * length[None, :]
        safe_v = np.where(small, 1.0, v)
        theta = np.where(
            small,
            np.where((x2 > 0) & (x1 < 0), math.pi, 0.0),
            np.arctan(x2 / safe_v) - np.arctan(x1 / safe_v),
        )
    value = (x2 * l2 - x2) - (x1 * l1 - x1) + v * np.where(small, 0.0, theta)
    du = l2 - l1
    gx = du * t[None, :, 0] + theta * n[None, :, 0]
    gy = du * t[None, :, 1] + theta * n[None, :, 1]
    return value, gx, gy


def _wave_part(fx, fy, sx, sy, k):
    """Smooth remainder ``R = G - ln r - ln r1`` and its field-point gradient."""
    big_x = fx - sx
    ax = np.abs(big_x)
    sgn = np.where(big_x >= 0.0, 1.0, -1.0)
    y = fy + sy
    w = y + 1j * np.where(ax > 0.0, ax, 1e-300)
    h = np.exp(k * w) * exp1(k * w)
    ek = np.exp(k * y)
    rad = ek * np.exp(1j * k * ax)
    value = -np.log(np.abs(w)) * 2.0 - 2.0 * h.real - 2j * math.pi * rad
    d_ax = -2.0 * (1j * k * h).real - 2j * math.pi * (1j * k) * rad
    d_y = -2.0 * (k * h).real - 2j * math.pi * k * rad
    return value, d_ax * sgn, d_y


def solve_section_radiation(
    contour: Sequence[Sequence[float]],
    omega: float,
    roll_axis: tuple[float, float] = (0.0, 0.0),
    rho: float = 1025.0,
    gravity: float = STANDARD_GRAVITY,
) -> SectionRadiation:
    """Added mass and damping of a section per unit length at ``omega`` (rad/s).

    ``contour`` is the wetted section, ordered from the starboard waterline
    (``x > 0``, ``y = 0``) down and round to the port waterline; ``y`` is up
    and the waterline is ``y = 0``. ``roll_axis`` is ``(x0, y0)``; for a roll
    axis through G, ``y0 = KG - draft``. Positive roll turns starboard up.
    """
    pts = np.asarray(contour, dtype=float)
    _check_contour(pts)
    try:
        omega = validate.positive("omega", omega)
        rho = validate.positive("rho", rho)
        gravity = validate.positive("gravity", gravity)
    except (TypeError, ValueError) as exc:
        raise SectionRadiationError(str(exc)) from exc
    k = omega**2 / gravity
    p1, p2 = pts[:-1], pts[1:]
    mids = 0.5 * (p1 + p2)
    tang = p2 - p1
    length = np.hypot(tang[:, 0], tang[:, 1])
    tang /= length[:, None]
    normal = np.column_stack([-tang[:, 1], tang[:, 0]])  # into the fluid
    x0, y0 = roll_axis
    modes = np.column_stack(
        [
            normal[:, 0],
            normal[:, 1],
            (mids[:, 0] - x0) * normal[:, 1] - (mids[:, 1] - y0) * normal[:, 0],
        ]
    )

    fx, fy = mids[:, 0], mids[:, 1]
    val_r, gx_r, gy_r = _log_panel(fx, fy, p1, p2)
    img1 = p1 * [1.0, -1.0]
    img2 = p2 * [1.0, -1.0]
    val_i, gx_i, gy_i = _log_panel(fx, fy, img1, img2)

    n_pan = len(mids)
    val_w = np.zeros((n_pan, n_pan), dtype=complex)
    gx_w = np.zeros_like(val_w)
    gy_w = np.zeros_like(val_w)
    for gxi, gwi in zip(_GAUSS_X, _GAUSS_W):
        q = p1 + 0.5 * (1.0 + gxi) * (p2 - p1)
        v, dx_, dy_ = _wave_part(fx[:, None], fy[:, None], q[None, :, 0], q[None, :, 1], k)
        weight = 0.5 * gwi * length[None, :]
        val_w += v * weight
        gx_w += dx_ * weight
        gy_w += dy_ * weight

    potential = val_r + val_i + val_w
    dndg = (gx_r + gx_i + gx_w) * normal[:, 0:1] + (gy_r + gy_i + gy_w) * normal[:, 1:2]
    sigma = np.linalg.solve(dndg, modes.astype(complex))
    phi = potential @ sigma

    force = -(modes * length[:, None]).T @ phi  # int phi_j n_i ds, sign for force
    added = rho * force.real
    damp = rho * omega * force.imag
    # Far field: G -> -2 pi i exp(K y) exp(i K |x - xi|) + o(1).
    far = np.zeros((3, 2), dtype=complex)
    for gxi, gwi in zip(_GAUSS_X, _GAUSS_W):
        q = p1 + 0.5 * (1.0 + gxi) * (p2 - p1)
        wgt = 0.5 * gwi * length
        ep = -2j * math.pi * np.exp(k * q[:, 1]) * np.exp(-1j * k * q[:, 0]) * wgt
        em = -2j * math.pi * np.exp(k * q[:, 1]) * np.exp(1j * k * q[:, 0]) * wgt
        far[:, 0] += ep @ sigma
        far[:, 1] += em @ sigma

    flags = []
    # Suppress relative noise for circular sections rotating about their centre.
    roll_energy = rho * omega * 0.5 * np.sum(np.abs(far[2]) ** 2)
    if abs(damp[2, 2] - roll_energy) > 0.01 * roll_energy + 1e-12:
        flags.append("roll_energy_mismatch")
    beam = pts[:, 0].max() - pts[:, 0].min()
    draft = -pts[:, 1].min()
    if k > 0.8 * first_irregular_wavenumber(beam, draft):
        flags.append("near_irregular_frequency")
    return SectionRadiation(
        omega=omega,
        wavenumber=k,
        roll_axis=(x0, y0),
        added_mass=added,
        damping=damp,
        far_field=far,
        panel_midpoints=mids,
        panel_lengths=length,
        potentials=phi,
        flags=tuple(flags),
        rho=rho,
        body_normals=modes,
    )

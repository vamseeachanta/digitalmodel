"""Roll damping from forced-roll and free-decay time histories (CFD or model test).

The second step of the prediction path for roll damping: a 2-D section CFD
(or a model test) of forced roll replaces the empirical eddy-making and
bilge-keel terms where they are least reliable (sharp or chined bilges, large
keels, wide shallow hulls, large amplitude). This module turns the time
histories into the coefficients the rest of the chain uses, and specifies the
forced-roll runs.

* :func:`forced_roll_coefficients`: equivalent linear damping and in-phase
  coefficient from imposed roll and the measured roll moment, over whole
  cycles (equal energy per cycle, the same rule as Chakrabarti 2001 eq. 4 and
  ITTC 7.5-02-07-04.5). Pass the pressure and viscous parts of the moment
  separately to split eddy making (pressure) from skin friction (shear).
* :func:`decay_coefficients`: damping ratio per half cycle from a free decay,
  and the fit ``zeta = r + s phi_a`` used by ITTC 7.5-02-07-04.5 and in
  published decay tests.
* :class:`ForcedRollCase`: one forced-roll CFD run of a hull section, with
  the nondimensional numbers that decide the regime and the mesh and time step
  limits; :meth:`ForcedRollCase.dynamic_mesh_dict` renders the OpenFOAM
  ``dynamicMeshDict`` with :mod:`digitalmodel.solvers.openfoam.motion`.

Sign convention: positive roll ``phi`` and moment ``M`` about the same axis;
a damping moment opposes the roll velocity, so ``B = -int M phi' dt /
int phi'**2 dt``.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

import numpy as np

from digitalmodel.common import validate

__all__ = [
    "DecayFit",
    "ForcedRollCase",
    "ForcedRollCoefficients",
    "ForcedRollDataError",
    "decay_coefficients",
    "forced_roll_coefficients",
]


class ForcedRollDataError(ValueError):
    """A time history too short, uneven or inconsistent to analyse."""


@dataclass(frozen=True)
class ForcedRollCoefficients:
    """Equivalent linear coefficients from whole cycles of forced roll.

    ``damping`` in moment units times s/rad; ``in_phase`` is the moment in
    phase with ``-phi`` per radian (``-omega**2 (I + A) + C`` contribution as
    measured), ``amplitude`` the fitted roll amplitude (rad), ``cycles`` the
    number of whole cycles used.
    """

    damping: float
    in_phase: float
    amplitude: float
    omega: float
    cycles: int

    def added_inertia(self, stiffness: float = 0.0, inertia: float = 0.0) -> float:
        """Added roll inertia from the in-phase part, given the hydrostatic
        ``stiffness`` included in the moment and any body ``inertia`` included."""
        return (stiffness - self.in_phase) / self.omega**2 - inertia


def _arrays(t: Sequence[float], *series: Sequence[float]) -> tuple[np.ndarray, ...]:
    """Require matching finite real vectors and at least 16 increasing times."""
    try:
        t = validate.finite_values("time", t)
        values = [validate.finite_values("series", s) for s in series]
    except ValueError as exc:
        raise ForcedRollDataError(str(exc)) from exc
    if t.ndim != 1 or len(t) < 16:
        raise ForcedRollDataError("time history needs at least 16 samples")
    if np.any(np.diff(t) <= 0.0):
        raise ForcedRollDataError("time must be finite and strictly increasing")
    if any(a.shape != t.shape for a in values):
        raise ForcedRollDataError("each series must be finite and match the time vector")
    return (t, *values)


def forced_roll_coefficients(
    t: Sequence[float],
    roll: Sequence[float],
    moment: Sequence[float],
    omega: float,
    skip_cycles: float = 2.0,
) -> ForcedRollCoefficients:
    """Damping and in-phase coefficient from forced roll at ``omega`` (rad/s).

    The first ``skip_cycles`` periods (start-up transient) are dropped and the
    largest whole number of remaining periods is used. The roll and moment are
    projected on ``sin`` and ``cos`` of ``omega t`` over that window (first
    harmonic), which is the equal-energy linearisation for a harmonic roll.
    Time (s), roll (rad) and moment must be equal-length finite real vectors
    with at least 16 strictly increasing times. Omega is positive and
    skip_cycles nonnegative, both finite real scalars. The largest time
    step overlapping the fit window must not exceed one sixteenth of a period.
    """
    t, roll, moment = _arrays(t, roll, moment)
    try:
        omega = validate.positive("omega", omega)
        skip_cycles = validate.non_negative("skip_cycles", skip_cycles)
    except (TypeError, ValueError) as exc:
        raise ForcedRollDataError(str(exc)) from exc
    period = 2.0 * math.pi / omega
    start = t[0] + skip_cycles * period
    if start < t[0]:
        raise ForcedRollDataError("analysis window starts before the time record")
    cycles = int(math.floor((t[-1] - start) / period + 1e-9))
    if cycles < 1:
        raise ForcedRollDataError("fewer than one whole cycle after the start-up window")
    end = start + cycles * period
    end = min(end, t[-1])
    # Resolve each cycle, including samples bracketing the window ends.
    # A large gap can bias both first-harmonic projections despite a high
    # total sample count. Require at least 16 intervals per cycle locally.
    used = (t[:-1] < end) & (t[1:] > start)
    if np.any(np.diff(t)[used] > period / 16 * (1 + 1e-9)):
        raise ForcedRollDataError("time gap exceeds 1/16 of the roll period")
    # Fit the mean with the harmonic. Gaps make the constant, sine and
    # cosine columns non-orthogonal even over a whole number of periods.
    window = (t >= start) & (t <= end)
    times = t[window]
    phase = omega * times
    if len(phase) < 15:
        raise ForcedRollDataError("too few samples in the analysis window")
    basis = np.column_stack((np.ones_like(phase), np.sin(phase), np.cos(phase)))
    signals = np.column_stack((roll[window], moment[window]))
    # Each sample represents the time between adjacent midpoints, clipped
    # to the whole-cycle window. With sampled endpoints these are trapezoid
    # weights. Scale both sides by sqrt(dt) to weight squared residuals by dt.
    midpoints = times[:-1] + np.diff(times) / 2
    scale = np.sqrt(np.diff(np.r_[start, midpoints, end]))[:, None]
    coef, _, rank, _ = np.linalg.lstsq(basis * scale, signals * scale, rcond=None)
    if rank < 3:
        raise ForcedRollDataError("insufficient phase coverage")
    phi, mom = coef[1] + 1j * coef[2]
    amp = abs(phi)
    if amp <= np.finfo(float).eps * len(phase) * np.max(np.abs(roll[window])):
        raise ForcedRollDataError("roll has no first-harmonic content at omega")
    # phi = amp sin(omega t + theta); velocity unit vector cos(omega t + theta).
    unit = phi / amp
    vel_dir = complex(-unit.imag, unit.real)  # cos component of the phasor
    m_vel = (mom.real * vel_dir.real + mom.imag * vel_dir.imag)
    m_disp = (mom.real * unit.real + mom.imag * unit.imag)
    damping = -m_vel / (omega * amp)
    in_phase = m_disp / amp
    return ForcedRollCoefficients(damping, -in_phase, amp, omega, cycles)


@dataclass(frozen=True)
class DecayFit:
    """Free-decay result: per-half-cycle ``(amplitude, zeta)`` and the line fit."""

    amplitudes: np.ndarray
    zetas: np.ndarray
    r: float
    s: float
    period: float

    def zeta(self, amplitude: float) -> float:
        return self.r + self.s * amplitude


def decay_coefficients(t: Sequence[float], roll: Sequence[float]) -> DecayFit:
    """Damping ratio per half cycle of a free roll decay and ``zeta = r + s phi_a``.

    Successive extrema ``phi_k`` (absolute values) give the logarithmic
    decrement over a half cycle, ``delta = ln(phi_k / phi_k+1)``, and
    ``zeta = delta / sqrt(pi**2 + delta**2)`` at the mean amplitude of the
    pair. Amplitudes are in the units of ``roll``; ``s`` is per those units.
    Extrema are located by parabolic interpolation of sampled peaks.
    """
    t, roll = _arrays(t, roll)
    y = roll
    # Consecutive nonzero slopes bracket a single peak or a rounded plateau.
    slopes = np.diff(y)
    changes = np.flatnonzero(slopes)
    peaks_t, peaks = [], []
    for left, right in zip(changes, changes[1:]):
        if np.sign(slopes[left]) == np.sign(slopes[right]):
            continue
        i = left + 1
        if y[i] * slopes[left] <= 0:
            raise ForcedRollDataError("successive extrema must alternate about zero")
        if i != right:
            peaks_t.append((t[i] + t[right]) / 2)
            peaks.append(abs(y[i]))
            continue
        y0, y1, y2 = y[i - 1], y[i], y[i + 1]
        den = y0 - 2 * y1 + y2
        off = 0.5 * (y0 - y2) / den if den != 0 else 0.0
        h = 0.5 * (t[i + 1] - t[i - 1])
        peaks_t.append(t[i] + off * h)
        peaks.append(abs(y1 - 0.25 * (y0 - y2) * off))
    if len(peaks) < 3:
        raise ForcedRollDataError("a decay needs at least three extrema")
    peaks = np.asarray(peaks)
    delta = np.log(peaks[:-1] / peaks[1:])
    zetas = delta / np.sqrt(math.pi**2 + delta**2)
    amps = 0.5 * (peaks[:-1] + peaks[1:])
    if len(amps) >= 2 and np.ptp(amps) > 0.0:
        s, r = np.polyfit(amps, zetas, 1)
    else:
        s, r = 0.0, float(np.mean(zetas))
    period = 2.0 * float(np.mean(np.diff(peaks_t)))
    return DecayFit(amps, zetas, float(r), float(s), period)


@dataclass(frozen=True)
class ForcedRollCase:
    """One 2-D forced-roll CFD run of a hull section.

    ``beam``, ``draft`` and ``corner`` describe the section (corner 0 for a
    sharp bilge); ``roll_axis_height`` is the axis height above the waterline.
    ``amplitude`` in rad, ``period`` in s, ``nu`` the kinematic viscosity.
    """

    beam: float
    draft: float
    roll_axis_height: float
    amplitude: float
    period: float
    corner: float = 0.0
    keel_breadth: float = 0.0
    nu: float = 1.19e-6
    gravity: float = 9.80665

    def __post_init__(self) -> None:
        for name in ("beam", "draft", "amplitude", "period", "nu", "gravity"):
            v = getattr(self, name)
            if not (math.isfinite(v) and v > 0.0):
                raise ForcedRollDataError(f"{name} must be finite and positive")
        if self.amplitude >= math.pi / 4:
            raise ForcedRollDataError("amplitude must be below 45 deg")

    @property
    def omega(self) -> float:
        return 2.0 * math.pi / self.period

    @property
    def bilge_lever(self) -> float:
        """Distance from the roll axis to the bilge corner."""
        return math.hypot(self.beam / 2.0, self.draft + self.roll_axis_height)

    @property
    def bilge_speed(self) -> float:
        """Peak bilge speed from roll, ``omega phi_a r_b``."""
        return self.omega * self.amplitude * self.bilge_lever

    @property
    def keulegan_carpenter(self) -> float:
        """Bilge excursion over the draught, ``2 pi phi_a r_b / d``: vortex size."""
        return 2.0 * math.pi * self.amplitude * self.bilge_lever / self.draft

    @property
    def reynolds(self) -> float:
        """``U_bilge * draft / nu``."""
        return self.bilge_speed * self.draft / self.nu

    @property
    def wavelength(self) -> float:
        return 2.0 * math.pi * self.gravity / self.omega**2

    def corner_cell(self) -> float:
        """Target cell size at the bilge: the smaller of 1 % of the draught,
        a tenth of a non-zero corner and a fifth of a non-zero keel."""
        sizes = [0.01 * self.draft]
        if self.corner > 0.0:
            sizes.append(self.corner / 10.0)
        if self.keel_breadth > 0.0:
            sizes.append(self.keel_breadth / 5.0)
        return min(sizes)

    def time_step(self, courant: float = 0.5) -> float:
        """Largest step for ``courant`` on the corner cell at the bilge speed,
        capped at 1/400 of a period."""
        return min(courant * self.corner_cell() / self.bilge_speed, self.period / 400.0)

    def tank_length(self) -> float:
        """VOF tank length: section plus two wavelengths each side (with beaches)."""
        return self.beam + 4.0 * self.wavelength

    def summary(self) -> dict:
        return {
            "omega": self.omega,
            "bilge_speed": self.bilge_speed,
            "KC": self.keulegan_carpenter,
            "Re": self.reynolds,
            "corner_cell": self.corner_cell(),
            "time_step": self.time_step(),
            "tank_length": self.tank_length(),
            "wavelength": self.wavelength,
        }

    def dynamic_mesh_dict(self) -> str:
        """OpenFOAM ``dynamicMeshDict`` for whole-mesh sinusoidal roll about the axis.

        2-D sections lie in the x-y plane of the article (x across, y up); in
        the OpenFOAM case the section is in the y-z plane with z up and roll
        about x, as :mod:`digitalmodel.solvers.openfoam.motion` expects.
        """
        from digitalmodel.solvers.openfoam.motion import (
            MotionType,
            PrescribedMotion,
            render_dynamic_mesh_dict,
        )

        motion = PrescribedMotion(
            MotionType.ROLL,
            math.degrees(self.amplitude),
            self.period,
            origin=(0.0, 0.0, self.roll_axis_height),
        )
        return render_dynamic_mesh_dict(motion)

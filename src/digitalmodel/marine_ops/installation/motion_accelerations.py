"""Vessel accelerations at named points in forward, port, up axes.

ABS Guide for Certification of Container Securing Systems (February 2017),
6/3.5-3.7, pp. 49-53, gives separate design load cases including gravity.

For prescribed harmonics and complex RAOs use J.M.J. Journée and W.W. Massie,
Offshore Hydromechanics, first edition, Delft University of Technology, 2001:
Eqs. 8.58-8.60 (p. 8-24) and 6.80-6.82 (p. 6-25). These are first-order
accelerations felt on board. Roll and pitch project gravity onto the deck.
The vertical response excludes static weight and second-order terms.
https://ocw.tudelft.nl/wp-content/uploads/OffshoreHydromechanics_Journee_Massie.pdf
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping
from dataclasses import dataclass
from math import cos, isfinite, radians, sin, sqrt, tau
from typing import Literal, NamedTuple
from warnings import warn

import numpy as np
from numpy.typing import ArrayLike

from .crane_tip_motion import _point_motion, _trapezoid, _wave_spectrum

PointM = tuple[float, float, float]
Points = Mapping[str, PointM]
_ORIGIN = (0.0, 0.0, 0.0)
_G = 9.81  # m/s²; deliberate rounded gravity for harmonic and spectral cases.


def _offsets(points: Points, centre_m: PointM) -> Iterator[tuple[str, PointM]]:
    """Yield signed lever arms in metres from a common datum."""
    if not points:
        raise ValueError("Provide at least one named point")
    if len(centre_m) != 3 or not all(map(isfinite, centre_m)):
        raise ValueError("centre_m must contain three finite coordinates")
    cx, cy, cz = map(float, centre_m)
    for name, point in points.items():
        if not name.strip() or len(point) != 3 or not all(map(isfinite, point)):
            raise ValueError("Each point needs a name and three finite coordinates")
        x, y, z = map(float, point)
        yield name, (x - cx, y - cy, z - cz)


@dataclass(frozen=True)
class ABSDesign:
    """ABS 6/3.5 design motions and particulars in SI units.

    Use length between perpendiculars, moulded beam, transverse GM and
    single amplitudes in degrees with full-cycle periods in seconds.
    The centre is (pitch centre forward of AP, 0, roll centre above
    baseline) in metres. Points must use the same AP/centreline/baseline
    datum. Supply motions appropriate to the loading condition.
    """

    length_m: float
    beam_m: float
    gm_m: float
    roll_deg: float
    roll_period_s: float
    pitch_deg: float
    pitch_period_s: float
    centre_m: PointM

    def __post_init__(self) -> None:
        for value in (
            self.length_m,
            self.beam_m,
            self.gm_m,
            self.roll_period_s,
            self.pitch_period_s,
        ):
            if not isfinite(value) or value <= 0:
                raise ValueError(
                    "Length, beam, GM and periods must be finite and positive"
                )
        if not (0 <= self.roll_deg < 90 and 0 <= self.pitch_deg < 90):
            raise ValueError("Design amplitudes must be in [0, 90) degrees")
        if len(self.centre_m) != 3 or self.centre_m[1] != 0:
            raise ValueError("ABS roll centre must be on the centreline")

    @property
    def a0_g(self) -> float:
        """Common acceleration in g, ABS 6/3.7, p. 51 (metric k_u = 1)."""
        b = self.beam_m
        if b <= 32.2:
            return 0.2012
        gm_term = 0.0618 * sqrt(self.gm_m)
        if b < 40:
            a0 = 0.2012 + (gm_term - 0.2125) * (b - 32.2) / 7.8
        else:
            a0 = 0.1407 + gm_term - 0.0038 * b
        return max(0.0, a0)


class ABSCase(NamedTuple):
    """Horizontal magnitudes and downward vertical load factors including weight."""

    longitudinal_g: float
    transverse_g: float
    vertical_max_g: float
    vertical_min_g: float


class ABSAccelerations(NamedTuple):
    """Separate ABS conditions A and B at one point."""

    roll_heave: ABSCase
    pitch_heave: ABSCase


def abs_accelerations(points: Points, design: ABSDesign) -> dict[str, ABSAccelerations]:
    """Calculate ABS 6/3.7.1 and 6/3.7.2 unrestricted-service loads in g.

    The empirical common acceleration supplies heave. Only condition A
    includes the longitudinal position factor k3 (6/3.7, Figure 2).
    The guide excludes parametric rolling and simultaneous extreme angles.
    """
    a0 = design.a0_g
    roll, pitch = radians(design.roll_deg), radians(design.pitch_deg)
    # Metric k_C includes conversion from degrees to radians and from m/s² to g.
    kr = 0.0701 * design.roll_deg / float(design.roll_period_s)**2
    kp = 0.0701 * design.pitch_deg / float(design.pitch_period_s)**2
    results = {}
    for name, (dx, dy, dz) in _offsets(points, design.centre_m):
        station = points[name][0] / design.length_m
        k3 = max(0.0, 0.5 * (0.2 - station) / 0.2, 0.7 * (station - 0.7) / 0.3)
        upper = 1 + (1 + k3) * a0
        lower = 1 + (1 - k3) * a0
        roll_heave = ABSCase(
            longitudinal_g=0.0,
            transverse_g=upper * sin(roll) + kr * abs(dz),
            vertical_max_g=upper * cos(roll) + kr * abs(dy),
            vertical_min_g=min(1.0, lower * cos(roll) - kr * abs(dy)),
        )
        pitch_heave = ABSCase(
            longitudinal_g=(1 + a0) * sin(pitch) + kp * abs(dz),
            transverse_g=0.0,
            vertical_max_g=(1 + a0) * cos(pitch) + kp * abs(dx),
            vertical_min_g=min(1.0, (1 + a0) * cos(pitch) - kp * abs(dx)),
        )
        results[name] = ABSAccelerations(roll_heave, pitch_heave)
    return results


class Acceleration(NamedTuple):
    """Body-axis components in m/s², excluding static vertical gravity."""

    longitudinal_m_s2: float
    transverse_m_s2: float
    vertical_m_s2: float


def _felt_accelerations(
    points: Points, centre_m: PointM, motion: np.ndarray, omega: np.ndarray
) -> Iterator[tuple[str, tuple[np.ndarray, np.ndarray, np.ndarray]]]:
    """Journee & Massie 8.58-8.60, with six rows of real or complex motions."""
    surge, sway, heave, roll, pitch, yaw = -(omega**2) * motion
    # Gravity depends on attitude, so all points share its projection.
    translation = (surge - _G * motion[4], sway + _G * motion[3], heave)
    for name, offset in _offsets(points, centre_m):
        yield name, _point_motion(translation, (roll, pitch, yaw), offset)


@dataclass(frozen=True)
class Harmonic:
    """Single amplitude (m or degrees), full period (s), cosine phase lead (deg)."""

    amplitude: float
    period_s: float
    phase_deg: float = 0.0

    def __post_init__(self) -> None:
        if not isfinite(self.period_s) or self.period_s <= 0:
            raise ValueError("period_s must be finite and positive")
        if (
            not isfinite(self.amplitude)
            or self.amplitude < 0
            or not isfinite(self.phase_deg)
        ):
            raise ValueError(
                "Expected a finite non-negative amplitude and finite phase"
            )


def harmonic_accelerations(
    points: Points,
    *,
    centre_m: PointM = _ORIGIN,
    time_s: float = 0.0,
    surge_m: Harmonic | None = None,
    sway_m: Harmonic | None = None,
    heave_m: Harmonic | None = None,
    roll_deg: Harmonic | None = None,
    pitch_deg: Harmonic | None = None,
    yaw_deg: Harmonic | None = None,
) -> dict[str, Acceleration]:
    """Signed acceleration at time_s for prescribed small harmonic motions.

    Use right-hand rotations about the forward, port and up axes. Omitted
    motions are zero. The value at a given time need not be the maximum.
    Accuracy degrades above about 10 degrees of rotational amplitude;
    exceeding this guidance emits UserWarning without changing the result.
    Gravity is linearised in roll and pitch, static vertical weight is
    excluded, and centripetal and other second-order terms are omitted.
    The guidance is not an error bound for a particular loading condition.
    """
    if not isfinite(time_s):
        raise ValueError("time_s must be finite")
    if any(
        angle is not None and angle.amplitude > 10
        for angle in (roll_deg, pitch_deg, yaw_deg)
    ):
        warn(
            "Rotational amplitude exceeds 10 degrees; first-order acceleration "
            "accuracy degrades and second-order terms are omitted.",
            UserWarning,
            stacklevel=2,
        )
    motion = np.zeros((6, 1))
    omega = np.zeros_like(motion)
    for i, wave in enumerate((surge_m, sway_m, heave_m, roll_deg, pitch_deg, yaw_deg)):
        if wave is not None:
            w = tau / wave.period_s
            omega[i, 0] = w
            motion[i, 0] = wave.amplitude * cos(w * time_s + radians(wave.phase_deg))
    motion[3:] = np.deg2rad(motion[3:])
    results = {}
    for name, values in _felt_accelerations(points, centre_m, motion, omega):
        results[name] = Acceleration(*(float(v[0]) for v in values))
    return results


class SpectralAcceleration(NamedTuple):
    """RMS and significant single amplitude (2 RMS) of each component."""

    rms: Acceleration
    significant: Acceleration


def spectral_accelerations(
    points: Points,
    omega_rad_s: ArrayLike,
    raos: ArrayLike,
    *,
    hs_m: float,
    tp_s: float,
    centre_m: PointM = _ORIGIN,
    spectrum_type: Literal["jonswap", "pm"] = "jonswap",
    gamma: float = 3.3,
) -> dict[str, SpectralAcceleration]:
    """Compute linear acceleration statistics at zero speed for one heading.

    Supply complex displacement RAOs at centre_m, shape (n, 6), with a
    common phase reference. Columns are surge, sway, heave (m/m), then
    right-hand roll, pitch, yaw (rad/m). Frequencies are positive rad/s.
    Hs is significant wave height in m and Tp is peak period in s.

    Journee & Massie 6.80-6.82, integrate |H_acc|² S on the supplied grid
    without extrapolation or band renormalisation. Resolve the spectral
    peak and high-frequency acceleration tail. The installation spectrum
    uses digitalmodel._jonswap normalisation, with gamma=1 for PM.
    """
    omega = np.asarray(omega_rad_s, dtype=float)
    if (
        omega.ndim != 1
        or omega.size < 2
        or not np.isfinite(omega).all()
        or omega[0] <= 0
        or np.any(np.diff(omega) <= 0)
    ):
        raise ValueError("Need at least two finite, positive, increasing frequencies")
    motion = np.asarray(raos, dtype=complex)
    if motion.shape != (omega.size, 6) or not np.isfinite(motion).all():
        raise ValueError("Expected finite complex RAOs with shape (n_frequencies, 6)")
    if not isfinite(hs_m) or hs_m < 0 or not isfinite(tp_s) or tp_s <= 0:
        raise ValueError(
            "Hs must be finite and non-negative and Tp finite and positive"
        )
    if spectrum_type.lower() == "jonswap" and not 1 <= gamma <= 7:
        raise ValueError("JONSWAP gamma must be in the qualified range [1, 7]")
    spectrum = _wave_spectrum(omega, hs_m, tp_s, spectrum_type, gamma)
    results = {}
    for name, transfer in _felt_accelerations(points, centre_m, motion.T, omega):
        rms = Acceleration(
            *(sqrt(_trapezoid(abs(h) ** 2 * spectrum, omega)) for h in transfer)
        )
        results[name] = SpectralAcceleration(rms, Acceleration(*(2 * a for a in rms)))
    return results

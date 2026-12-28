"""Crane tip motion transfer function.

Computes motion at an arbitrary point on a vessel (e.g. crane tip) from
vessel RAOs at the centre of gravity using a geometric transfer function.

For small-angle rotations, the crane tip displacement is:

    x_tip = x_cog + theta x r

where theta is the small rotation vector and r is the position vector from CoG to
crane tip. In the frequency domain this becomes:

    RAO_tip_heave(w) = RAO_heave(w) + y*RAO_roll(w) - x*RAO_pitch(w)
    RAO_tip_surge(w) = RAO_surge(w) + z*RAO_pitch(w) - y*RAO_yaw(w)
    RAO_tip_sway(w)  = RAO_sway(w)  - z*RAO_roll(w)  + x*RAO_yaw(w)

where (x, y, z) is the crane tip position relative to vessel CoG and
rotational RAOs are in rad/m in these equations; ``crane_tip_raos`` takes
deg/m input and converts it.

Reference: DNV-RP-C205 §7.2, standard motion transfer approach.
"""
from __future__ import annotations

import numpy as np

from digitalmodel._jonswap import normalising_factor
from digitalmodel.common import validate
from .models import Vessel, CraneTipConfig

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def _complex_rao(amplitude: np.ndarray, phase_deg: np.ndarray) -> np.ndarray:
    """Convert amplitude + phase (deg) to complex RAO."""
    return amplitude * np.exp(1j * np.deg2rad(phase_deg))


def _decompose_complex(z: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Convert complex RAO back to amplitude + phase (deg)."""
    return np.abs(z), np.rad2deg(np.angle(z))


def _rotational_to_rad(amplitude: np.ndarray, unit: str = "deg/m") -> np.ndarray:
    """Convert rotational RAO amplitude from deg/m to rad/m if needed."""
    if unit == "deg/m":
        return np.deg2rad(amplitude)
    return amplitude


def _point_motion(
    translation: tuple[np.ndarray, np.ndarray, np.ndarray],
    rotation: tuple[np.ndarray, np.ndarray, np.ndarray],
    offset_m: tuple[float, float, float],
) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    """Linear rigid-body transfer for displacements or their time derivatives.

    Forward, port, up axes with right-hand rotations in radians.
    J.M.J. Journée and W.W. Massie, Offshore Hydromechanics, first edition,
    Delft University of Technology, 2001, Eqs. 8.52-8.54, pp. 8-22 to 8-23.
    https://ocw.tudelft.nl/wp-content/uploads/OffshoreHydromechanics_Journee_Massie.pdf

    Equation 8.54 prints a minus sign for the roll term, unlike the plus
    sign in its derivatives 8.57 and 8.60. The right-hand cross product
    used here agrees with those derivatives.
    """
    surge, sway, heave = translation
    roll, pitch, yaw = rotation
    x, y, z = offset_m
    return (
        surge + z * pitch - y * yaw,
        sway - z * roll + x * yaw,
        heave + y * roll - x * pitch,
    )


def point_derivative_raos(
    displacement_rao: np.ndarray, frequencies: np.ndarray
) -> tuple[np.ndarray, np.ndarray]:
    """Velocity and acceleration RAOs from a complex displacement RAO.

    For x(t) = Re{X e^(i w t)}: velocity = i w X, acceleration = -w^2 X
    (Journee and Massie 2001, Eqs. 8.57 and 8.60). Amplitudes are w|X| and
    w^2|X|; phases lead the displacement by 90 and 180 degrees. Example:
    0.5 m/m at w = 0.6 rad/s gives 0.30 m/s per m and 0.18 m/s^2 per m.

    ``frequencies`` [rad/s] has shape (n_freq,) and broadcasts over any
    trailing heading axis of ``displacement_rao``.
    """
    z = np.asarray(displacement_rao, dtype=complex)
    w = np.asarray(frequencies, dtype=float).reshape((-1,) + (1,) * (z.ndim - 1))
    return 1j * w * z, -(w**2) * z


def crane_tip_raos(
    vessel: Vessel,
    crane_tip: CraneTipConfig | None = None,
    *,
    derivatives: bool = False,
) -> dict[str, dict[str, np.ndarray]]:
    """Compute RAOs at crane tip from vessel CoG RAOs.

    Parameters
    ----------
    vessel : Vessel
        Vessel with complete 6-DOF RAOs.
    crane_tip : CraneTipConfig, optional
        Override crane tip position. Defaults to vessel.crane_tip.

    derivatives : bool
        Also return velocity and acceleration RAOs (``point_derivative_raos``)
        under 'velocity_amplitude' [m/s per m], 'velocity_phase',
        'acceleration_amplitude' [m/s^2 per m] and 'acceleration_phase'.

    Returns
    -------
    dict
        Crane tip RAOs with keys 'surge', 'sway', 'heave'.
        Each value: {'amplitude': (n_freq, n_hdg), 'phase': (n_freq, n_hdg)}.

    Raises
    ------
    ValueError
        If vessel does not have complete 6-DOF RAOs, or an RAO, the tip
        position or (with ``derivatives``) a frequency is NaN or infinite.
    """
    if not vessel.has_complete_raos():
        raise ValueError(f"Vessel '{vessel.name}' missing required DOFs")

    tip = crane_tip or vessel.crane_tip
    x, y, z = tip.x_m, tip.y_m, tip.z_m
    rao = vessel.rao_data
    # Input rule #5364: refuse NaN and infinity where they enter (#6309).
    if not np.all(np.isfinite(np.asarray([x, y, z], dtype=float))):
        raise ValueError("crane tip position must be finite")
    for dof in ("surge", "sway", "heave", "roll", "pitch", "yaw"):
        for part in ("amplitude", "phase"):
            if not np.all(np.isfinite(np.asarray(rao[dof][part], dtype=float))):
                raise ValueError(f"{dof} {part} must contain finite values")
    if derivatives and not np.all(
        np.isfinite(np.asarray(vessel.rao_frequencies, dtype=float))
    ):
        raise ValueError("rao_frequencies must contain finite values")

    # Build complex RAOs for translational DOFs
    surge_c = _complex_rao(rao["surge"]["amplitude"], rao["surge"]["phase"])
    sway_c = _complex_rao(rao["sway"]["amplitude"], rao["sway"]["phase"])
    heave_c = _complex_rao(rao["heave"]["amplitude"], rao["heave"]["phase"])

    # Build complex RAOs for rotational DOFs, converting deg/m -> rad/m
    roll_amp_rad = _rotational_to_rad(rao["roll"]["amplitude"])
    pitch_amp_rad = _rotational_to_rad(rao["pitch"]["amplitude"])
    yaw_amp_rad = _rotational_to_rad(rao["yaw"]["amplitude"])

    roll_c = roll_amp_rad * np.exp(1j * np.deg2rad(rao["roll"]["phase"]))
    pitch_c = pitch_amp_rad * np.exp(1j * np.deg2rad(rao["pitch"]["phase"]))
    yaw_c = yaw_amp_rad * np.exp(1j * np.deg2rad(rao["yaw"]["phase"]))

    surge_tip_c, sway_tip_c, heave_tip_c = _point_motion(
        (surge_c, sway_c, heave_c), (roll_c, pitch_c, yaw_c), (x, y, z)
    )

    result = {}
    for name, complex_rao in [
        ("surge", surge_tip_c),
        ("sway", sway_tip_c),
        ("heave", heave_tip_c),
    ]:
        amp, phase = _decompose_complex(complex_rao)
        result[name] = {"amplitude": amp, "phase": phase}
        if derivatives:
            vel, acc = point_derivative_raos(complex_rao, vessel.rao_frequencies)
            for key, value in (("velocity", vel), ("acceleration", acc)):
                amp_d, phase_d = _decompose_complex(value)
                result[name][f"{key}_amplitude"] = amp_d
                result[name][f"{key}_phase"] = phase_d

    return result


def crane_tip_significant_motion(
    tip_rao_amplitude: np.ndarray,
    hs_m: float,
    tp_s: float,
    frequencies: np.ndarray,
    spectrum_type: str = "jonswap",
    gamma: float = 3.3,
) -> float:
    """Significant single-amplitude crane tip motion from spectral analysis.

    Integrates tip RAO^2 * S(w) to get m0, then returns 2*sqrt(m0) as the
    significant single-amplitude motion (the significant double amplitude
    is 4*sqrt(m0)).

    Parameters
    ----------
    tip_rao_amplitude : np.ndarray
        Crane tip RAO amplitude [m/m] at each frequency, shape (n_freq,).
    hs_m : float
        Significant wave height [m].
    tp_s : float
        Peak spectral period [s].
    frequencies : np.ndarray
        Frequencies [rad/s], shape (n_freq,).
    spectrum_type : str
        Wave spectrum: 'jonswap' (default) or 'pm' (Pierson-Moskowitz).
    gamma : float
        JONSWAP peak enhancement factor (default 3.3).

    Returns
    -------
    float
        Significant single-amplitude motion [m].
    """
    tip_rao_amplitude, frequencies = _validate_amplitudes(tip_rao_amplitude, frequencies)
    S = _wave_spectrum(frequencies, hs_m, tp_s, spectrum_type, gamma)

    # Response spectrum
    m0 = _trapezoid(tip_rao_amplitude**2 * S, frequencies)
    return 2.0 * np.sqrt(m0)


def crane_tip_significant_velocity(
    tip_rao_amplitude: np.ndarray,
    hs_m: float,
    tp_s: float,
    frequencies: np.ndarray,
    spectrum_type: str = "jonswap",
    gamma: float = 3.3,
) -> float:
    """Significant single-amplitude crane tip velocity [m/s].

    v_sig = 2 * sqrt(m2) where m2 = integral of w^2 * RAO^2 * S(w) dw.
    """
    tip_rao_amplitude, frequencies = _validate_amplitudes(tip_rao_amplitude, frequencies)
    S = _wave_spectrum(frequencies, hs_m, tp_s, spectrum_type, gamma)
    m2 = _trapezoid(frequencies**2 * tip_rao_amplitude**2 * S, frequencies)
    return 2.0 * np.sqrt(m2)


def crane_tip_significant_acceleration(
    tip_rao_amplitude: np.ndarray,
    hs_m: float,
    tp_s: float,
    frequencies: np.ndarray,
    spectrum_type: str = "jonswap",
    gamma: float = 3.3,
) -> float:
    """Significant single-amplitude acceleration [m/s^2].

    a_sig = 2 * sqrt(m4) where m4 = integral of w^4 * RAO^2 * S(w) dw.
    """
    tip_rao_amplitude, frequencies = _validate_amplitudes(tip_rao_amplitude, frequencies)
    S = _wave_spectrum(frequencies, hs_m, tp_s, spectrum_type, gamma)
    m4 = _trapezoid(frequencies**4 * tip_rao_amplitude**2 * S, frequencies)
    return 2.0 * np.sqrt(m4)


def response_statistics(
    rao_amplitude: np.ndarray,
    frequencies: np.ndarray,
    wave_spectrum: np.ndarray,
    duration_s: float = 10800.0,
) -> dict:
    """Significant and most probable maximum (MPM) displacement, velocity, acceleration.

    Spectral moments of the displacement response S_x = |RAO|^2 S(w):
    m_k = integral of w^k S_x dw (trapezoid on the supplied grid). Velocity
    and acceleration are the processes with spectra w^2 S_x and w^4 S_x.
    For each process with variance m (m0, m2 or m4) and next even moment m':

    - significant single amplitude = 2 sqrt(m)
    - Tz = 2 pi sqrt(m / m'), N = duration_s / Tz
    - Rayleigh MPM = sqrt(m) * sqrt(2 ln N)

    The Rayleigh peak law F(x) = 1 - exp(-x^2 / (2 sigma^2)) and its largest of
    N peaks are derived in ``orcawave/docs/engineering-citations.md`` (R1);
    the statistics come from ``orcawave.motion_statistics.short_term_statistics``.
    The narrow-band assumption is not checked against the spectral bandwidth.
    A zero response returns zeros.
    """
    from digitalmodel.orcawave.motion_statistics import (
        compute_response_spectrum,
        short_term_statistics,
    )

    duration_s = validate.positive("duration_s", duration_s)
    # A complex RAO is reduced to its modulus; np.abs keeps a numpy.ma mask,
    # so a hidden entry is still refused by the check below.
    if np.iscomplexobj(rao_amplitude):
        rao_amplitude = np.abs(rao_amplitude)
    rao, omega = _validate_amplitudes(rao_amplitude, frequencies)
    s_wave = validate.non_negative_values("wave_spectrum", wave_spectrum)
    if s_wave.shape != omega.shape:
        raise ValueError("wave_spectrum must match frequencies")
    moments = {f"m{k}": float(_trapezoid(omega**k * rao**2 * s_wave, omega))
               for k in (0, 2, 4)}
    out = {"moments": moments, "duration_s": float(duration_s),
           "mpm_basis": "Rayleigh MPM = sigma * sqrt(2 ln N), N = duration / Tz"}
    for power, name in ((0, "displacement"), (1, "velocity"), (2, "acceleration")):
        if moments["m0"] == 0.0:
            out[name] = {"significant": 0.0, "rms": 0.0, "tz_s": None, "mpm": 0.0}
            continue
        stats = short_term_statistics(
            compute_response_spectrum(omega, omega**power * rao, s_wave), duration_s)
        out[name] = {"significant": stats.significant_single_amplitude, "rms": stats.rms,
                     "tz_s": stats.mean_zero_crossing_period, "mpm": stats.most_probable_maximum}
    return out


def point_motion_statistics(
    tip_rao_amplitude: np.ndarray,
    hs_m: float,
    tp_s: float,
    frequencies: np.ndarray,
    duration_s: float = 10800.0,
    spectrum_type: str = "jonswap",
    gamma: float = 3.3,
) -> dict:
    """``response_statistics`` for a JONSWAP or PM sea on the RAO frequency grid."""
    tip_rao_amplitude, frequencies = _validate_amplitudes(tip_rao_amplitude, frequencies)
    S = _wave_spectrum(frequencies, hs_m, tp_s, spectrum_type, gamma)
    return response_statistics(tip_rao_amplitude, frequencies, S, duration_s)


def _validate_amplitudes(tip_rao_amplitude, frequencies):
    """Return (amplitudes, frequencies) as float arrays after domain checks.

    Accepted domain: amplitudes finite and >= 0, frequencies finite, >= 0 and
    strictly increasing, both 1-D of the same length (at least two). The
    checks go through ``digitalmodel.common.validate`` so a masked entry,
    boolean, complex, time or text value is refused before any cast drops it.
    """
    tip_rao_amplitude = validate.non_negative_values("tip_rao_amplitude", tip_rao_amplitude)
    frequencies = validate.non_negative_values("frequencies", frequencies)
    if (frequencies.ndim != 1 or frequencies.size < 2 or tip_rao_amplitude.shape != frequencies.shape
            or np.any(np.diff(frequencies) <= 0)):
        raise ValueError("RAOs need at least two matching, increasing nonnegative frequencies")
    return tip_rao_amplitude, frequencies


def _wave_spectrum(
    frequencies: np.ndarray, hs_m: float, tp_s: float, spectrum_type: str, gamma: float
) -> np.ndarray:
    hs_m = validate.non_negative("hs_m", hs_m)
    tp_s = validate.positive("tp_s", tp_s)
    gamma = validate.positive("gamma", gamma)
    if not isinstance(spectrum_type, str):
        raise TypeError(f"spectrum_type must be text, got {spectrum_type!r}")
    name = spectrum_type.lower()
    if name == "pm":
        gamma = 1.0
    elif name != "jonswap":
        raise ValueError(f"Unknown spectrum type {spectrum_type!r}. Expected 'jonswap' or 'pm'.")
    return _jonswap_spectrum(frequencies, hs_m, 2 * np.pi / tp_s, gamma)


def _jonswap_spectrum(
    omega: np.ndarray,
    hs: float,
    wp: float,
    gamma: float = 3.3,
) -> np.ndarray:
    """JONSWAP wave spectrum S(w) [m^2 s/rad].

    S(w) = C_gamma * (alpha * g^2 / w^5) * exp(-5/4 * (wp/w)^4) * gamma^a

    Parametric form with alpha derived from Hs. The full-spectrum energy
    multiplier is independent of the supplied frequency grid; finite grids
    retain their bandwidth loss. See docs/domains/installation/
    jonswap-normalisation.md for the public source and numerical basis.
    """
    if not np.isfinite(hs) or hs < 0:
        raise ValueError("hs_m must be finite and >= 0")
    if not np.isfinite(wp) or wp <= 0:
        raise ValueError("wp must be finite and positive")
    if not np.isfinite(gamma) or gamma <= 0:
        raise ValueError("gamma must be finite and positive")
    if not np.all(np.isfinite(omega) & (omega >= 0)):
        raise ValueError("frequencies must contain finite values >= 0")

    g = 9.80665

    # Spectral width parameter
    sigma = np.where(omega <= wp, 0.07, 0.09)

    # Peak enhancement
    a = np.exp(-0.5 * ((omega - wp) / (sigma * wp)) ** 2)

    # Pierson-Moskowitz base
    alpha_pm = (5.0 / 16.0) * hs**2 * wp**4 / g**2
    # SIMA JONSWAP Spectra sections 1-2 (accessed 2026-10-22):
    # beta=1.25, sigma=0.07/0.09; Hs²/16 fixes the energy scale.
    # Use the integrated shape instead of the approximate logarithmic fit.
    C_gamma = normalising_factor(gamma)

    with np.errstate(divide="ignore", invalid="ignore"):
        S_pm = (alpha_pm * g**2 / omega**5) * np.exp(-1.25 * (wp / omega) ** 4)
        S = (S_pm * C_gamma) * gamma**a

    # The spectrum tends to zero at the origin. No other bin can be discarded.
    S = np.where(omega == 0, 0.0, S)
    if not np.all(np.isfinite(S)):
        raise ValueError("wave spectrum must be finite")
    return S

"""
ABOUTME: Forward speed corrections for hydrodynamic coefficients.

Implements DNV-RP-C205 §7.4 encounter frequency transformation and
strip-theory speed corrections for added mass and damping.  These are
analytical corrections applied post-solve — no Capytaine wrapper
modification required.

References
----------
DNV-RP-C205 (2021), §7.4 Forward Speed Effects.
Salvesen, Tuck & Faltinsen (1970), strip theory speed corrections.
"""

from __future__ import annotations

import logging
from typing import Optional

import numpy as np

logger = logging.getLogger(__name__)


# ---------------------------------------------------------------------------
# Wave number (dispersion relation)
# ---------------------------------------------------------------------------


def wave_number(
    omega: np.ndarray,
    water_depth: float = np.inf,
    g: float = 9.81,
    max_iter: int = 50,
    tol: float = 1e-10,
) -> np.ndarray:
    """Solve the linear dispersion relation for wave number k.

    Deep water::

        k = omega^2 / g

    Finite depth (Newton iteration)::

        omega^2 = g * k * tanh(k * h)

    Parameters
    ----------
    omega : ndarray
        Angular frequencies [rad/s].  Shape (n_omega,).
    water_depth : float
        Water depth [m].  Use ``np.inf`` for deep water.
    g : float
        Gravitational acceleration [m/s²].
    max_iter : int
        Maximum Newton iterations for finite depth.
    tol : float
        Convergence tolerance for Newton iteration.

    Returns
    -------
    ndarray
        Wave numbers [1/m].  Same shape as *omega*.

    Raises
    ------
    ValueError
        If the water depth is NaN, zero or negative (``np.inf`` is deep water),
        or if *omega* is not finite.
    ArithmeticError
        If the Newton iteration does not meet *tol* in *max_iter* steps (HL-11).
    """
    if not water_depth > 0:
        raise ValueError(f"water_depth must be > 0 or np.inf, got {water_depth!r}")
    omega = np.atleast_1d(np.asarray(omega, dtype=float))
    if not np.all(np.isfinite(omega)):
        raise ValueError("omega must be finite")
    k_deep = omega**2 / g

    if not np.isfinite(water_depth):
        return k_deep

    # Finite depth: Newton iteration on f(k) = omega^2 - g*k*tanh(k*h) = 0
    h = water_depth
    k = k_deep.copy()  # Initial guess: deep water

    for _ in range(max_iter):
        tanh_kh = np.tanh(k * h)
        f = omega**2 - g * k * tanh_kh
        # df/dk = -g * (tanh(kh) + k*h*(1 - tanh^2(kh)))
        df = -g * (tanh_kh + k * h * (1.0 - tanh_kh**2))
        # Protect against zero derivative
        mask = np.abs(df) > 1e-30
        delta = np.zeros_like(k)
        delta[mask] = f[mask] / df[mask]
        k -= delta
        k = np.maximum(k, 1e-12)  # Ensure positive

        if np.max(np.abs(delta), initial=0.0) < tol:
            return k

    raise ArithmeticError(
        f"wave_number did not converge to {tol} in {max_iter} iterations "
        f"at water_depth={water_depth}"
    )


# ---------------------------------------------------------------------------
# Encounter frequency
# ---------------------------------------------------------------------------


def encounter_frequency(
    omega: np.ndarray,
    forward_speed: float,
    heading_rad: np.ndarray,
    water_depth: float = np.inf,
    g: float = 9.81,
) -> np.ndarray:
    """Compute encounter frequency array.

    DNV-RP-C205 §7.4.1::

        omega_e = omega - k * U * cos(beta)

    where k is the wave number from the dispersion relation and beta
    is the wave propagation heading relative to the vessel's direction
    of travel (beta = pi is head seas, beta = 0 is following seas; this
    matches the Capytaine wave-direction convention used for the RAOs).

    Parameters
    ----------
    omega : ndarray
        Wave angular frequencies [rad/s].  Shape (n_omega,).
    forward_speed : float
        Forward speed [m/s].
    heading_rad : ndarray
        Wave headings [rad].  Shape (n_heading,).
    water_depth : float
        Water depth [m].  Use ``np.inf`` for deep water.
    g : float
        Gravitational acceleration [m/s²].

    Returns
    -------
    ndarray
        Encounter frequencies [rad/s].  Shape (n_omega, n_heading).

    Notes
    -----
    Head seas (beta=pi): omega_e > omega (frequency increases)
    Following seas (beta=0): omega_e < omega (frequency decreases)
    """
    if not np.isfinite(forward_speed):
        raise ValueError(f"forward_speed must be finite, got {forward_speed!r}")
    omega = np.atleast_1d(np.asarray(omega, dtype=float))
    heading_rad = np.atleast_1d(np.asarray(heading_rad, dtype=float))

    k = wave_number(omega, water_depth, g)

    # omega_e[i, j] = omega[i] - k[i] * U * cos(heading[j])
    omega_e = omega[:, np.newaxis] - (
        k[:, np.newaxis] * forward_speed * np.cos(heading_rad[np.newaxis, :])
    )

    return omega_e


# ---------------------------------------------------------------------------
# RAO speed correction
# ---------------------------------------------------------------------------


def correct_rao_for_speed(
    rao_result: object,
    forward_speed: float,
    water_depth: float = np.inf,
    g: float = 9.81,
    n_encounter_freq: Optional[int] = None,
) -> object:
    """Re-map RAO from wave frequency to encounter frequency domain.

    For each heading, computes the encounter frequency mapping and
    interpolates RAO amplitudes onto a regular encounter frequency grid.

    Parameters
    ----------
    rao_result : RAOResult
        Capytaine RAO result (wave-frequency domain).
    forward_speed : float
        Forward speed [m/s].
    water_depth : float
        Water depth [m].
    g : float
        Gravitational acceleration [m/s²].
    n_encounter_freq : int, optional
        Number of encounter frequency points.  Defaults to same as
        input frequency count.

    Returns
    -------
    RAOResult
        New RAOResult with encounter-frequency coordinates.
        The ``omegas`` field contains encounter frequencies.  Grid points
        outside a heading's mapped encounter-frequency band are NaN, not
        zero, and the boolean array ``encounter_valid_mask`` (shape
        ``(n_out, n_heading)``) is attached to the result to mark the
        points that carry mapped data.  Phases (degrees) are interpolated
        through the complex RAO, so a pair at 170 and -170 deg gives 180 deg,
        not 0.  ``rao_phase`` is None when the input has no phases.

    Raises
    ------
    ValueError
        If the RAO result has no frequencies or amplitudes, or headings
        are missing for a multi-heading amplitude array, or the forward
        speed or water depth is invalid.

    Notes
    -----
    Regions where the encounter frequency mapping is non-monotonic
    (following seas near critical speed) are handled by retaining only
    the portion where omega_e is increasing.  The remainder of the grid
    for that heading is NaN (not evaluated).
    """
    from digitalmodel.hydrodynamics.capytaine.models import RAOResult

    omegas = rao_result.omegas
    headings = rao_result.headings
    amp = rao_result.rao_amplitude   # (n_omega, n_heading, n_dof)
    phase = rao_result.rao_phase     # (n_omega, n_heading, n_dof)

    # HL-02: missing solver output is an error, not zero-speed RAOs
    # passed through as if corrected.
    if omegas is None or amp is None:
        raise ValueError(
            "correct_rao_for_speed: RAO result has no omegas or "
            "rao_amplitude; the forward-speed correction is not evaluated"
        )
    amp = np.asarray(amp, dtype=float)
    if headings is None:
        if amp.ndim != 3 or amp.shape[1] != 1:
            raise ValueError(
                "correct_rao_for_speed: headings are None for an amplitude "
                f"array of shape {amp.shape}"
            )
        headings = np.zeros(1)

    # Review finding 1: the wave-frequency grid may be in any order. Sort it
    # so the monotonic-region search below starts at the lowest frequency.
    omegas = np.asarray(omegas, dtype=float)
    order = np.argsort(omegas, kind="stable")
    omegas = omegas[order]
    amp = amp[order]
    if phase is not None:
        phase = np.asarray(phase, dtype=float)[order]

    n_omega = len(omegas)
    n_heading = len(headings)
    n_dof = amp.shape[-1]
    n_out = n_encounter_freq or n_omega

    # Compute encounter frequency grid
    omega_e = encounter_frequency(omegas, forward_speed, headings, water_depth, g)

    # Build regular encounter frequency grid
    omega_e_min = float(np.nanmin(omega_e[omega_e > 0])) if np.any(omega_e > 0) else 0.01
    omega_e_max = float(np.nanmax(omega_e))
    omega_e_grid = np.linspace(omega_e_min, omega_e_max, n_out)

    # Interpolate RAO for each heading and DOF
    # HL-02: unmapped points are NaN (not evaluated), never zero response.
    new_amp = np.full((n_out, n_heading, n_dof), np.nan)
    # A missing phase stays missing: zeros would read as a computed phase.
    new_phase = None if phase is None else np.full((n_out, n_heading, n_dof), np.nan)
    valid_mask = np.zeros((n_out, n_heading), dtype=bool)

    for j in range(n_heading):
        oe_col = omega_e[:, j] if omega_e.ndim > 1 else omega_e[:, 0]

        # Find monotonically increasing region
        mono_mask = np.ones(n_omega, dtype=bool)
        for i in range(1, n_omega):
            if oe_col[i] <= oe_col[i - 1]:
                mono_mask[i:] = False
                break

        oe_mono = oe_col[mono_mask]
        if len(oe_mono) < 2:
            logger.warning(
                "Heading index %d has fewer than 2 monotonic encounter "
                "frequencies; RAO left as NaN (not evaluated)",
                j,
            )
            continue

        valid_mask[:, j] = (omega_e_grid >= oe_mono[0]) & (
            omega_e_grid <= oe_mono[-1]
        )
        for d in range(n_dof):
            amp_mono = amp[mono_mask, j, d]

            new_amp[:, j, d] = np.interp(
                omega_e_grid, oe_mono, amp_mono,
                left=np.nan, right=np.nan,
            )
            if phase is not None:
                # Degrees wrap at +/-180, so the angle itself is not interpolated.
                transfer = amp_mono * np.exp(1j * np.deg2rad(phase[mono_mask, j, d]))
                new_phase[:, j, d] = np.rad2deg(np.angle(np.interp(
                    omega_e_grid, oe_mono, transfer,
                    left=complex(np.nan, np.nan), right=complex(np.nan, np.nan),
                )))

    # Build new RAOResult
    periods_e = np.where(omega_e_grid > 0, 2 * np.pi / omega_e_grid, np.inf)

    result = RAOResult(
        rao=None,  # Complex RAO not trivially remapped
        rao_amplitude=new_amp,
        rao_phase=new_phase,
        omegas=omega_e_grid,
        periods=periods_e,
        headings=headings,
        dof_names=rao_result.dof_names,
        dataset=None,
    )
    result.encounter_valid_mask = valid_mask
    return result


# ---------------------------------------------------------------------------
# Strip theory speed corrections for A and B
# ---------------------------------------------------------------------------


def strip_theory_speed_correction(
    added_mass: np.ndarray,
    damping: np.ndarray,
    omegas: np.ndarray,
    forward_speed: float,
    length_bp: float,
) -> tuple[np.ndarray, np.ndarray]:
    """Apply first-order strip-theory speed-dependent corrections.

    Simplified Salvesen-Tuck-Faltinsen corrections for added mass
    and radiation damping at forward speed.

    The primary effect is a coupling between heave-pitch (indices 2,4)
    and surge-pitch (indices 0,4) that grows linearly with speed::

        A_35(U) = A_35(0) - U * A_33(0) / omega
        B_35(U) = B_35(0) - U * B_33(0) / omega

    Parameters
    ----------
    added_mass : ndarray
        Zero-speed added mass, shape (n_omega, 6, 6).
    damping : ndarray
        Zero-speed radiation damping, shape (n_omega, 6, 6).
    omegas : ndarray
        Angular frequencies [rad/s], shape (n_omega,). Must be > 0 when the
        speed is not zero: the correction is singular at zero frequency.
    forward_speed : float
        Forward speed [m/s].
    length_bp : float
        Length between perpendiculars [m]. Checked, but it does not enter the
        correction: the matrices are dimensional.

    Returns
    -------
    (corrected_added_mass, corrected_damping)
        Both shape (n_omega, 6, 6).

    Raises
    ------
    ValueError
        For non-finite matrices, frequencies or speed, a length that is not
        finite and > 0, mismatched shapes, or a frequency <= 0 at non-zero
        speed (HL-23).

    References
    ----------
    Salvesen, Tuck & Faltinsen (1970), Ship Motions and Sea Loads.
    DNV-RP-C205 (2021) §7.4.
    """
    omegas = np.atleast_1d(np.asarray(omegas, dtype=float))
    expected = (len(omegas), 6, 6)
    for name, matrix in (("added_mass", added_mass), ("damping", damping)):
        if np.shape(matrix) != expected:
            raise ValueError(f"{name} must have shape {expected}, got {np.shape(matrix)}")
        if not np.all(np.isfinite(matrix)):
            raise ValueError(f"{name} must be finite")
    if not np.all(np.isfinite(omegas)):
        raise ValueError("omegas must be finite")
    if not np.isfinite(forward_speed):
        raise ValueError(f"forward_speed must be finite, got {forward_speed!r}")
    if not (np.isfinite(length_bp) and length_bp > 0):
        raise ValueError(f"length_bp must be finite and > 0, got {length_bp!r}")

    A = added_mass.copy()
    B = damping.copy()

    if abs(forward_speed) < 1e-6:
        return A, B

    if np.any(omegas <= 0):
        raise ValueError("omegas must be > 0 for a forward-speed correction")

    U = forward_speed
    n_omega = len(omegas)

    for i in range(n_omega):
        w = omegas[i]

        # Heave-pitch coupling correction (indices 2=heave, 4=pitch)
        A[i, 2, 4] -= U * A[i, 2, 2] / w
        A[i, 4, 2] -= U * A[i, 2, 2] / w
        B[i, 2, 4] -= U * B[i, 2, 2] / w
        B[i, 4, 2] -= U * B[i, 2, 2] / w

        # Surge-pitch coupling correction (indices 0=surge, 4=pitch)
        A[i, 0, 4] -= U * A[i, 0, 0] / w
        B[i, 0, 4] -= U * B[i, 0, 0] / w

        # Sway-yaw coupling correction (indices 1=sway, 5=yaw)
        A[i, 1, 5] -= U * A[i, 1, 1] / w
        B[i, 1, 5] -= U * B[i, 1, 1] / w

    return A, B


__all__ = [
    "encounter_frequency",
    "wave_number",
    "correct_rao_for_speed",
    "strip_theory_speed_correction",
]

"""
ABOUTME: Forward speed corrections for hydrodynamic coefficients.

Encounter-frequency transformation, re-mapping of zero-speed RAOs onto the
encounter frequency, and the strip-theory forward-speed terms of added mass
and damping.  These are analytical corrections applied post-solve; no
Capytaine wrapper modification is required.

References
----------
Salvesen, Tuck & Faltinsen (1970), Ship motions and sea loads, Trans. SNAME 78
(speed-dependent added mass and damping; see
:func:`strip_theory_speed_correction` for the derivation).
Timman & Newman (1962), The coupled damping coefficients of a symmetric ship.
"""

from __future__ import annotations

import logging
from typing import Optional

import numpy as np

from digitalmodel.common import validate as _v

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
        Gravitational acceleration [m/s²]. The default 9.81 is not standard
        gravity (9.80665); it gives a k about 3.4e-4 smaller in deep water.
    max_iter : int
        Maximum Newton iterations for finite depth.
    tol : float
        Relative convergence tolerance for the Newton iteration: it stops
        when ``max(|delta k| / k) < tol`` over all frequencies above zero
        (``omega = 0`` returns the floor value ``k = 1e-12``).

    Returns
    -------
    ndarray
        Wave numbers [1/m].  Same shape as *omega*.

    Raises
    ------
    ValueError
        If *omega*, the water depth or *g* is a boolean or holds one
        (#6393), if the water depth is
        NaN, zero or negative (``np.inf`` is deep water),
        if *g* is not finite and positive, or if *omega* is not finite or is
        negative, or if a positive *omega* gives omega^2, omega^2 / g or
        (finite depth) omega^2 h / g that is not a finite normal float
        (#6392). *omega* is read by ``validate.finite_values``, so text,
        complex, masked entries and time values (``timedelta64``,
        ``datetime64``) are refused too, as ValueError.
    ArithmeticError
        If the Newton iteration does not meet *tol* in *max_iter* steps (HL-11).
    """
    for name, value in (("omega", omega), ("water_depth", water_depth), ("g", g)):
        if _holds_boolean(value):
            raise ValueError(f"{name} must be a number, not a boolean, got {value!r}")
    if not water_depth > 0:
        raise ValueError(f"water_depth must be > 0 or np.inf, got {water_depth!r}")
    # #3327 F1: g = 0 gave infinite k, a negative g negative k, NaN a NaN array.
    if not (np.isfinite(g) and g > 0):
        raise ValueError(f"g must be finite and > 0 m/s^2, got {g!r}")
    omega = np.atleast_1d(_v.finite_values("omega", omega))
    if np.any(omega < 0.0):
        raise ValueError("omega must be >= 0 rad/s (wave angular frequency)")
    _check_dispersion_range(omega, water_depth, g)
    k_deep = omega**2 / g

    if not np.isfinite(water_depth):
        return k_deep

    # Finite depth: Newton iteration on f(k) = omega^2 - g*k*tanh(k*h) = 0
    h = water_depth
    k = k_deep.copy()  # Initial guess: deep water
    active = omega > 0.0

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

        # #6391: relative stop.  An absolute 1e-10 rad/m let k ~ 1e-7 rad/m
        # (periods over ~20,000 s) stop at a relative step of ~1e-3.  k is
        # floored at 1e-12 above, so the division is safe.  omega = 0 has
        # the root k = 0, which the floor holds at 1e-12; it is left out of
        # the test because its relative step never shrinks.
        rel = np.abs(delta[active]) / k[active]
        if np.max(rel, initial=0.0) < tol:
            return k

    raise ArithmeticError(
        f"wave_number did not converge to {tol} in {max_iter} iterations "
        f"at water_depth={water_depth}"
    )


def _check_dispersion_range(omega: np.ndarray, water_depth: float, g: float) -> None:
    """Refuse a positive omega whose omega^2, omega^2 / g or omega^2 h / g leaves float range (#6392).

    Each term must be finite and at least the smallest normal double
    (``np.finfo(float).tiny``, about 2.2e-308). Before, an overflow of
    omega^2 returned inf, and an underflow returned the floor 1e-12 (0.0 in
    deep water), both without an error. This is a floating-point
    domain check, not a physical limit. ``omega = 0`` keeps its floor value
    and is not checked; ``water_depth = inf`` (deep water) skips the depth term.
    """
    positive = omega[omega > 0.0]
    tiny = np.finfo(float).tiny
    with np.errstate(over="ignore", under="ignore"):
        omega_squared = positive * positive
        terms = [("omega^2", omega_squared), ("omega^2 / g", omega_squared / g)]
        if np.isfinite(water_depth):
            terms.append(("omega^2 h / g", omega_squared / g * water_depth))
    for name, term in terms:
        bad = ~(np.isfinite(term) & (term >= tiny))
        if np.any(bad):
            raise ValueError(
                f"{name} is outside the floating-point range for omega "
                f"{positive[bad].tolist()!r} rad/s (water_depth={water_depth!r} m, g={g!r} m/s2)"
            )


def _holds_boolean(value: object) -> bool:
    """True for a bool, a NumPy bool, a boolean array or column, or an array holding one.

    ``float()`` and NumPy arithmetic read ``np.array(True)``, ``np.array([True])``
    (a bool table column through ``.to_numpy()``) and an object array holding a
    bool as 1, so an ``isinstance`` test alone misses them (#6608 read).
    """
    if isinstance(value, (bool, np.bool_)):
        return True
    if hasattr(value, "to_numpy") and not isinstance(value, np.ndarray):
        # A categorical column reports kind "O" but is not object, and a
        # DataFrame has no single dtype; both hide a bool (#7354 read).
        value = value.to_numpy()
    dtype = getattr(value, "dtype", None)
    if getattr(dtype, "kind", None) == "b":
        return True
    if dtype is None and not isinstance(value, (list, tuple)):
        return False
    if dtype is not None and dtype != object:
        return False
    try:
        cells = np.asarray(value, dtype=object).ravel()
    except (TypeError, ValueError):
        return False
    return any(_holds_boolean(cell) for cell in cells)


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

    Doppler shift of the wave phase seen from a vessel moving at speed U
    in +x::

        omega_e = omega - k * U * cos(beta)

    where k is the wave number from the dispersion relation and beta
    is the wave propagation heading relative to the vessel's direction
    of travel (beta = pi is head seas, beta = 0 is following seas; this
    matches the Capytaine wave-direction convention used for the RAOs).

    Derivation: the incident wave ``cos(omega*t - k*(X*cos(beta) +
    Y*sin(beta)))`` in earth axes, with ``X = x + U*t`` in vessel axes, has
    the phase ``(omega - k*U*cos(beta))*t - k*(x*cos(beta) + y*sin(beta))``.
    Units: k [1/m] * U [m/s] is rad/s.
    ``manifest.yaml`` attributes this formula to DNV-RP-C205 (2021) S7.4.1;
    that clause text was not checked against the standard here.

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
    heading_rad = np.atleast_1d(_v.finite_values("heading_rad", heading_rad))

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
# Strip-theory forward-speed terms
# ---------------------------------------------------------------------------

#: Terms of Salvesen, Tuck and Faltinsen (1970) that the zero-speed 6x6
#: matrices cannot supply, so :func:`strip_theory_speed_correction` leaves
#: them out.  The returned matrices exclude them; they are not approximated.
STRIP_THEORY_OMITTED_TERMS: tuple[str, ...] = (
    "transom (aft-end) terms: they need the sectional added mass and damping "
    "of the aftmost section and its x position, not the integrated matrices",
    "speed-dependent roll damping B_44 (viscous, eddy and lift parts): not a "
    "potential-flow radiation term",
    "surge rows and columns (index 0): surge is outside slender-body strip "
    "theory; they are returned unchanged",
)


def strip_theory_speed_correction(
    added_mass: np.ndarray,
    damping: np.ndarray,
    omega_e: np.ndarray,
    forward_speed: float,
    length_bp: float,
) -> tuple[np.ndarray, np.ndarray]:
    """Add the Salvesen-Tuck-Faltinsen forward-speed terms to zero-speed A and B.

    Strip theory without transom terms (Salvesen, Tuck and Faltinsen 1970,
    speed-dependent coefficients; Timman and Newman 1962 for the symmetry).
    Indices are 1-based in the formulas and 0-based in the arrays (surge 0,
    sway 1, heave 2, roll 3, pitch 4, yaw 5).  ``A(0)`` and ``B(0)`` are the
    input matrices; ``U`` is the forward speed and ``w`` the encounter
    frequency::

        A_35 = A_35(0) - U/w^2 * B_33(0)     B_35 = B_35(0) + U * A_33(0)
        A_53 = A_53(0) + U/w^2 * B_33(0)     B_53 = B_53(0) - U * A_33(0)
        A_55 = A_55(0) + U^2/w^2 * A_33(0)   B_55 = B_55(0) + U^2/w^2 * B_33(0)
        A_26 = A_26(0) + U/w^2 * B_22(0)     B_26 = B_26(0) - U * A_22(0)
        A_62 = A_62(0) - U/w^2 * B_22(0)     B_62 = B_62(0) + U * A_22(0)
        A_66 = A_66(0) + U^2/w^2 * A_22(0)   B_66 = B_66(0) + U^2/w^2 * B_22(0)
        A_46 = A_46(0) + U/w^2 * B_42(0)     B_46 = B_46(0) - U * A_42(0)
        A_64 = A_64(0) - U/w^2 * B_24(0)     B_64 = B_64(0) + U * A_24(0)

    All other terms carry no speed term in this theory and are returned
    unchanged.  The pairs satisfy ``A_jk(U) = A_kj(-U)`` and
    ``B_jk(U) = B_kj(-U)`` when ``A(0)`` and ``B(0)`` are symmetric.

    Derivation (time factor ``exp(i w t)``; the coefficients are real and do
    not depend on that choice).  The radiation force is
    ``T_jk = w^2 A_jk - i w B_jk = -rho * int_S n_j (i w - U d/dx) phi_k dS``.
    The body condition ``d(phi_j)/dn = i w n_j + U m_j`` with ``m_5 = n_3``,
    ``m_6 = -n_2`` and ``m_j = 0`` otherwise gives ``phi_5 = (-x + U/(i w))
    phi_3`` and ``phi_6 = (x - U/(i w)) phi_2``.  Tuck's theorem without end
    terms turns ``int_S n_j d(phi)/dx dS`` into ``int_S m_j phi dS``, so
    ``T_jk = -i w rho int_S n_j phi_k dS + rho U int_S m_j phi_k dS``.  With
    the sectional ``t_kk = w^2 a_kk - i w b_kk`` and the zero-speed integrals
    ``int x^n t dx`` replaced by the matching entries of ``A(0)``, ``B(0)``,
    ``T_35 = T_35(0) + (U/(i w)) T_33`` and ``T_53 = T_53(0) - (U/(i w)) T_33``,
    ``T_55 = T_55(0) + (U/w)^2 T_33``; sway-yaw and roll-yaw follow with the
    opposite sign of ``m_6``.  Splitting real and imaginary parts gives the
    formulas above.

    Units: ``U/w^2 * B`` and ``U * A`` have the units of the coupled entry
    (kg m for A_35 from kg/s, kg m/s for B_35 from kg); ``U^2/w^2`` is m^2.

    Parameters
    ----------
    added_mass : ndarray
        Zero-speed added mass, shape (n_omega, 6, 6), evaluated at
        *omega_e*.  Axes: x forward (direction of travel), y to port, z up,
        rotations right-handed about the reference point of the matrices
        (positive pitch is bow down, positive yaw is bow to port).
    damping : ndarray
        Zero-speed radiation damping, shape (n_omega, 6, 6), at *omega_e*.
    omega_e : ndarray
        Encounter frequencies [rad/s], shape (n_omega,): the oscillation
        frequencies at which *added_mass* and *damping* were solved.  They
        are not wave frequencies; convert wave frequencies with
        :func:`encounter_frequency` and solve the radiation problem at the
        result.  Must be > 0 when the speed is not zero.
    forward_speed : float
        Forward speed U [m/s], positive in +x.  A negative value is motion
        astern, for which the same formulas hold.
    length_bp : float
        Length between perpendiculars [m]. Checked, but it does not enter the
        correction: the matrices are dimensional.

    Returns
    -------
    (corrected_added_mass, corrected_damping)
        Both shape (n_omega, 6, 6).  The terms named in
        :data:`STRIP_THEORY_OMITTED_TERMS` are not included.

    Raises
    ------
    ValueError
        For non-finite matrices, frequencies or speed, a length that is not
        finite and > 0, mismatched shapes, or a frequency <= 0 at non-zero
        speed (HL-23).

    Notes
    -----
    The zero-speed matrices take the place of the strip integrals
    ``int x^n a(x) dx``.  When they come from a 3D panel solve, the result is
    a hybrid: 3D zero-speed coefficients with strip-theory speed terms.

    References
    ----------
    Salvesen, N., Tuck, E. O. and Faltinsen, O. (1970). Ship motions and sea
    loads. Trans. SNAME 78, 250-287 (speed-dependent added mass and damping
    coefficients, without and with transom terms).
    Timman, R. and Newman, J. N. (1962). The coupled damping coefficients of
    a symmetric ship. J. Ship Research 5(4), 1-7.
    """
    omega_e = np.atleast_1d(np.asarray(omega_e, dtype=float))
    expected = (len(omega_e), 6, 6)
    for name, matrix in (("added_mass", added_mass), ("damping", damping)):
        if np.shape(matrix) != expected:
            raise ValueError(f"{name} must have shape {expected}, got {np.shape(matrix)}")
        if not np.all(np.isfinite(matrix)):
            raise ValueError(f"{name} must be finite")
    if not np.all(np.isfinite(omega_e)):
        raise ValueError("omegas (omega_e) must be finite")
    if not np.isfinite(forward_speed):
        raise ValueError(f"forward_speed must be finite, got {forward_speed!r}")
    if not (np.isfinite(length_bp) and length_bp > 0):
        raise ValueError(f"length_bp must be finite and > 0, got {length_bp!r}")

    A0 = np.asarray(added_mass, dtype=float)
    B0 = np.asarray(damping, dtype=float)
    A = A0.copy()
    B = B0.copy()

    if abs(forward_speed) < 1e-6:
        return A, B

    if np.any(omega_e <= 0):
        raise ValueError(
            "omegas (omega_e) must be > 0 for a forward-speed correction"
        )

    U = float(forward_speed)
    s = U / omega_e**2          # U / w^2       [m s]
    s2 = U * s                  # U^2 / w^2     [m^2]
    SWAY, HEAVE, ROLL, PITCH, YAW = 1, 2, 3, 4, 5

    # Heave-pitch and pitch.
    A[:, HEAVE, PITCH] -= s * B0[:, HEAVE, HEAVE]
    A[:, PITCH, HEAVE] += s * B0[:, HEAVE, HEAVE]
    B[:, HEAVE, PITCH] += U * A0[:, HEAVE, HEAVE]
    B[:, PITCH, HEAVE] -= U * A0[:, HEAVE, HEAVE]
    A[:, PITCH, PITCH] += s2 * A0[:, HEAVE, HEAVE]
    B[:, PITCH, PITCH] += s2 * B0[:, HEAVE, HEAVE]

    # Sway-yaw and yaw.
    A[:, SWAY, YAW] += s * B0[:, SWAY, SWAY]
    A[:, YAW, SWAY] -= s * B0[:, SWAY, SWAY]
    B[:, SWAY, YAW] -= U * A0[:, SWAY, SWAY]
    B[:, YAW, SWAY] += U * A0[:, SWAY, SWAY]
    A[:, YAW, YAW] += s2 * A0[:, SWAY, SWAY]
    B[:, YAW, YAW] += s2 * B0[:, SWAY, SWAY]

    # Roll-yaw.
    A[:, ROLL, YAW] += s * B0[:, ROLL, SWAY]
    A[:, YAW, ROLL] -= s * B0[:, SWAY, ROLL]
    B[:, ROLL, YAW] -= U * A0[:, ROLL, SWAY]
    B[:, YAW, ROLL] += U * A0[:, SWAY, ROLL]

    return A, B


__all__ = [
    "STRIP_THEORY_OMITTED_TERMS",
    "encounter_frequency",
    "wave_number",
    "correct_rao_for_speed",
    "strip_theory_speed_correction",
]

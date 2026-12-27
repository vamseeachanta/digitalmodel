#!/usr/bin/env python3
"""
ABOUTME: PlaningMotionSolver — RK4 integrator for coupled heave/pitch EOMs
of a planing hull in regular head-sea waves, plus PlaningRAO dataclass and
the compute_rao() convenience entry point.

Physical model (2D+t strip theory, Tavakoli 2026):
- Perturbation motion about the dynamic planing equilibrium.
- Excitation from wave-induced relative velocity and wave surface.
- Wagner water-entry force provides added mass and nonlinear slam.
- Restoring stiffness from waterplane area (heave) and planing lift (pitch).
- Radiation damping via derivative of added mass (proportional to velocity).

Equations of motion (perturbation coordinates):
    (m + A33)*eta3_ddot + B33*eta3_dot + C33*eta3 = F_exc3(t)
    (Iyy + A55)*eta5_ddot + B55*eta5_dot + C55*eta5 = F_exc5(t)

with nonlinear coupling from slam forces.

Wave steepness: eps = k*a. When eps > 0 the wave-entry velocity has
a clipped positive half-cycle that produces harmonic response.

RAO extraction: harmonic fit after damping decay.
"""

import math
from dataclasses import dataclass
from typing import Optional, Tuple

import numpy as np

from .geometry import PlaningHullGeometry
from .strip_model import PlaningStripModel

# Physical constants
G: float = 9.81  # gravitational acceleration [m/s^2]
RHO_WATER: float = 1025.0  # water density [kg/m^3]


# ---------------------------------------------------------------------------
# Output dataclass
# ---------------------------------------------------------------------------

@dataclass
class PlaningRAO:
    """
    Response amplitude operators and phase angles for a planing hull.

    Amplitudes are non-dimensionalised:
      heave_rao = eta3_amplitude / wave_amplitude  [m/m]
      pitch_rao = eta5_amplitude / (k * wave_amplitude)  [rad/rad]

    Parameters
    ----------
    heave_rao : float
        Non-dimensional heave amplitude [-].
    pitch_rao : float
        Non-dimensional pitch amplitude [-].
    heave_phase : float
        Heave phase relative to wave crest [rad].
    pitch_phase : float
        Pitch phase relative to wave crest [rad].
    second_harmonic_heave : float
        2nd-harmonic heave amplitude / wave_amplitude [-].
    assumptions : tuple of str
        Values that the solver estimated or fixed, because no input gave them.
    """

    heave_rao: float
    pitch_rao: float
    heave_phase: float
    pitch_phase: float
    second_harmonic_heave: float
    assumptions: Tuple[str, ...] = ()


# ---------------------------------------------------------------------------
# Solver class
# ---------------------------------------------------------------------------

class PlaningMotionSolver:
    """
    Coupled heave-pitch RK4 solver for a planing hull in regular head seas.

    Solves perturbation motion about the dynamic planing equilibrium using
    Wagner strip theory with linearised restoring and radiation damping.

    Parameters
    ----------
    geometry : PlaningHullGeometry
        Hull principal dimensions.
    dt : float
        RK4 time step [s]. Default 0.005 s.
    n_strips : int
        Number of strips for the strip model. Default 20.
    rho : float
        Water density [kg/m^3]. Default 1025.
    damping_fraction : float
        Fraction of critical damping added as radiation damping. Default 0.1.
    mass_kg, iyy_kg_m2 : float, optional
        Displacement mass and pitch inertia about the LCG. An omitted value is
        estimated from the hull dimensions and named in ``assumptions`` (PS-15).

    The restoring terms are hydrostatic: planing lift and its change with speed
    are not modelled.
    """

    def __init__(
        self,
        geometry: PlaningHullGeometry,
        dt: float = 0.005,
        n_strips: int = 20,
        rho: float = RHO_WATER,
        damping_fraction: float = 0.10,
        mass_kg: Optional[float] = None,
        iyy_kg_m2: Optional[float] = None,
    ) -> None:
        for name, value in (("mass_kg", mass_kg), ("iyy_kg_m2", iyy_kg_m2)):
            if value is not None and not (math.isfinite(value) and value > 0):
                raise ValueError(f"{name} must be finite and > 0, got {value}")
        self.geometry = geometry
        self.dt = dt
        self.rho = rho
        self.damping_fraction = damping_fraction
        self.strip_model = PlaningStripModel(geometry, n_strips=n_strips, rho=rho)

        # Hull inertia parameters (Fridsma-style: uniform mass distribution)
        self._mass = self._estimate_mass() if mass_kg is None else mass_kg
        self._iyy = self._estimate_iyy() if iyy_kg_m2 is None else iyy_kg_m2

        notes = [
            "waterplane area coefficient 0.75",
            f"damping {damping_fraction:g} of critical in heave and pitch",
            "hydrostatic restoring; no speed-dependent planing lift",
        ]
        if mass_kg is None:
            notes.append(f"mass {self._mass:.6g} kg from a 0.6-filled wedge")
        if iyy_kg_m2 is None:
            notes.append(f"pitch inertia {self._iyy:.6g} kg m2 from k_yy = 0.25 L")
        self.assumptions: Tuple[str, ...] = tuple(notes)

    # ------------------------------------------------------------------
    # Mass / inertia estimates
    # ------------------------------------------------------------------

    def _estimate_mass(self) -> float:
        """
        Estimate hull displacement mass from hull dimensions.

        Uses a prismatic wedge approximation:
            Volume ≈ (B^2 * tan(beta) / 4) * L * fill_fraction
        fill_fraction ~ 0.6 for typical planing hull.
        """
        geom = self.geometry
        tan_b = math.tan(geom.deadrise_rad)
        vol = (geom.beam * geom.beam * tan_b / 4.0) * geom.length * 0.6
        return self.rho * vol

    def _estimate_iyy(self) -> float:
        """
        Pitch moment of inertia about LCG.

        Approximation: Iyy = k_yy^2 * m, k_yy ≈ 0.25 * L.
        """
        k_yy = 0.25 * self.geometry.length
        return self._mass * k_yy * k_yy

    # ------------------------------------------------------------------
    # Added mass and restoring coefficients
    # ------------------------------------------------------------------

    def _total_added_mass(self) -> Tuple[float, float]:
        """
        Compute total vertical added mass A33 and pitch added moment A55.

        Uses maximum half-wetted beam = B/2 for each strip.
        """
        sm = self.strip_model
        geom = self.geometry
        c_max = geom.half_beam

        a33 = 0.0
        a55 = 0.0
        for xi in sm.strip_x:
            x_lcg = geom.lcg - xi
            ma = sm.added_mass_per_length(c_max) * sm.dx
            a33 += ma
            a55 += ma * x_lcg * x_lcg

        return a33, a55

    def _restoring_coefficients(self) -> Tuple[float, float, float, float]:
        """
        Linearised heave restoring (C33) and pitch restoring (C55).

        Heave restoring: waterplane area stiffness
            C33 = rho * g * Awp
            Awp ≈ L * B * Cwp  (waterplane area coefficient ~0.75 for planing)

        Pitch restoring: buoyancy metacentric
            C55 = rho * g * V * GM_L  where GM_L ≈ (L^2/12) for uniform
            Simplified: C55 = rho*g*Awp * (L^2/12)

        Also compute radiation damping fractions based on critical damping.
        """
        geom = self.geometry
        c_wp = 0.75  # waterplane area coefficient
        awp = geom.length * geom.beam * c_wp

        c33 = self.rho * G * awp
        c55 = self.rho * G * awp * (geom.length ** 2) / 12.0

        a33, a55 = self._total_added_mass()
        m_eff3 = self._mass + a33
        m_eff5 = self._iyy + a55

        # Radiation damping: fraction of critical damping
        omega_n3 = math.sqrt(max(c33 / m_eff3, 1e-10))
        omega_n5 = math.sqrt(max(c55 / m_eff5, 1e-10))
        b33 = 2.0 * self.damping_fraction * m_eff3 * omega_n3
        b55 = 2.0 * self.damping_fraction * m_eff5 * omega_n5

        return c33, c55, b33, b55

    # ------------------------------------------------------------------
    # Wave kinematics
    # ------------------------------------------------------------------

    @staticmethod
    def _wave_number(omega: float) -> float:
        """Deep-water wave number: k = omega^2 / g, with g = ``G`` = 9.81 m/s^2.

        This is the deep-water limit of omega^2 = g k tanh(k h), not the
        finite-depth relation.
        """
        return omega * omega / G

    def _wave_surface(
        self,
        x: float,
        t: float,
        omega: float,
        wave_amp: float,
        k: float,
        speed: float,
    ) -> float:
        """
        Second-order Stokes wave surface elevation at (x, t) in ship-fixed frame.

        In head seas (ship moves in +x, wave comes from +x):
            encounter phase: phi = k*x + omega_e*t
        First-order:  zeta1 = a*cos(phi)
        Second-order: zeta2 = (k*a^2/2)*cos(2*phi)
        """
        omega_e = omega + k * speed
        phi = k * x + omega_e * t
        zeta1 = wave_amp * math.cos(phi)
        zeta2 = (k * wave_amp * wave_amp / 2.0) * math.cos(2.0 * phi)
        return zeta1 + zeta2

    def _wave_vertical_velocity(
        self,
        x: float,
        t: float,
        omega: float,
        wave_amp: float,
        k: float,
        speed: float,
    ) -> float:
        """
        Vertical water-particle velocity at the free surface (z=0).

        w(x, t) = -a * omega * sin(k*x + omega_e*t)
        """
        omega_e = omega + k * speed
        phi = k * x + omega_e * t
        return -wave_amp * omega * math.sin(phi)

    # ------------------------------------------------------------------
    # Excitation force computation
    # ------------------------------------------------------------------

    def _excitation_forces(
        self,
        t: float,
        speed: float,
        omega: float,
        wave_amp: float,
        k: float,
    ) -> Tuple[float, float]:
        """
        Compute wave-excitation heave force and pitch moment.

        Uses the relative motion principle: excitation = integral of
        strip slam forces due to wave orbital velocity alone.

        F_exc3 = sum_strips [ F_slam(w_wave) * dx ]
        M_exc5 = sum_strips [ F_slam(w_wave) * (-x_lcg) * dx ]

        The quasi-steady slam force varies with entry speed and elapsed contact time.
        This generates 2nd-harmonic content when w_wave has 1st-order amplitude.
        """
        sm = self.strip_model
        geom = self.geometry

        f3 = 0.0
        m5 = 0.0

        encounter = omega + k * speed
        for xi in sm.strip_x:
            x_lcg = geom.lcg - xi
            # Wave vertical velocity at strip (only from wave, not hull motion)
            w_wave = self._wave_vertical_velocity(
                xi, t, omega, wave_amp, k, speed
            )
            # Slam force only when wave hits from below (positive w_wave upward)
            # Upward entry begins at the trough (phase pi). Freeze the
            # instantaneous entry speed over that contact for the wedge law.
            phase = (k * xi + encounter * t) % math.tau
            contact = max(phase - math.pi, 0.0) / encounter
            f_slam = sm.water_entry_force_per_length(
                v_n=max(w_wave, 0.0), dt=contact
            ) * sm.dx

            f3 += f_slam
            m5 += f_slam * (-x_lcg)

        return f3, m5

    # ------------------------------------------------------------------
    # RK4 integrator
    # ------------------------------------------------------------------

    def integrate(
        self,
        speed: float,
        wave_freq: float,
        wave_steepness: float,
        t_total: float,
    ) -> Tuple[np.ndarray, np.ndarray, np.ndarray]:
        """
        Integrate coupled heave-pitch EOMs via RK4.

        Model equations (perturbation about equilibrium):
            m_eff3 * eta3_ddot + b33 * eta3_dot + c33 * eta3 = F_exc3(t)
            m_eff5 * eta5_ddot + b55 * eta5_dot + c55 * eta5 = F_exc5(t)

        Parameters
        ----------
        speed : float
            Forward speed [m/s].
        wave_freq : float
            Wave frequency omega [rad/s].
        wave_steepness : float
            Wave steepness epsilon = k * a.
        t_total : float
            Total integration time [s].

        Returns
        -------
        t_arr : ndarray  Time array [s].
        heave_arr : ndarray  Heave time series [m].
        pitch_arr : ndarray  Pitch time series [rad].
        """
        _validate_motion_inputs(speed, wave_freq, wave_steepness, self.dt)
        if isinstance(t_total, (bool, np.bool_)) or not math.isfinite(t_total) or t_total <= 0:
            raise ValueError("t_total must be finite and positive")
        k = self._wave_number(wave_freq)
        wave_amp = wave_steepness / k if k > 0.0 else 0.0

        a33, a55 = self._total_added_mass()
        c33, c55, b33, b55 = self._restoring_coefficients()
        m_eff3 = self._mass + a33
        m_eff5 = self._iyy + a55

        n_steps = max(2, int(t_total / self.dt))
        t_arr = np.zeros(n_steps)
        heave_arr = np.zeros(n_steps)
        pitch_arr = np.zeros(n_steps)

        state = np.zeros(4)  # [eta3, eta3_dot, eta5, eta5_dot]

        def _deriv(s: np.ndarray, ti: float) -> np.ndarray:
            eta3, v3, eta5, v5 = s
            f3, m5 = self._excitation_forces(ti, speed, wave_freq, wave_amp, k)
            dsdt = np.zeros(4)
            dsdt[0] = v3
            dsdt[1] = (f3 - b33 * v3 - c33 * eta3) / m_eff3
            dsdt[2] = v5
            dsdt[3] = (m5 - b55 * v5 - c55 * eta5) / m_eff5
            return dsdt

        for i in range(n_steps):
            t_arr[i] = i * self.dt
            heave_arr[i] = state[0]
            pitch_arr[i] = state[2]

            ti = i * self.dt
            k1 = _deriv(state, ti)
            k2 = _deriv(state + 0.5 * self.dt * k1, ti + 0.5 * self.dt)
            k3 = _deriv(state + 0.5 * self.dt * k2, ti + 0.5 * self.dt)
            k4 = _deriv(state + self.dt * k3, ti + self.dt)
            state = state + (self.dt / 6.0) * (k1 + 2.0 * k2 + 2.0 * k3 + k4)

        return t_arr, heave_arr, pitch_arr


# ---------------------------------------------------------------------------
# High-level entry point
# ---------------------------------------------------------------------------

def _whole_periods(n_samples: int, dt: float, omega_e: float) -> float:
    """Length [s] of the whole encounter periods that n_samples steps cover."""
    period = 2.0 * math.pi / omega_e
    return math.floor(n_samples * dt / period) * period


def _harmonics(
    t: np.ndarray, y: np.ndarray, omega_e: float
) -> Tuple[Tuple[float, float], Tuple[float, float]]:
    """Amplitude and phase of y at omega_e and 2 omega_e.

    Least-squares fit of y = c + sum_n (a_n cos(n w t) + b_n sin(n w t)), n = 1, 2.
    With A_n = sqrt(a_n^2 + b_n^2) and phi_n = atan2(-b_n, a_n) each term is
    A_n cos(n w t + phi_n). The fit is made at the encounter frequency itself, so
    it has no leakage between FFT bins (PS-15). The wave crest is at x = 0 at
    t = 0, so the phase is relative to the crest.
    """
    columns = [np.ones_like(t)]
    for n in (1, 2):
        columns += [np.cos(n * omega_e * t), np.sin(n * omega_e * t)]
    coefficients, _, rank, _ = np.linalg.lstsq(np.column_stack(columns), y, rcond=None)
    if rank < len(columns):
        raise ValueError("rank-deficient harmonic fit")
    _, a1, b1, a2, b2 = coefficients
    return (
        (math.hypot(a1, b1), math.atan2(-b1, a1)),
        (math.hypot(a2, b2), math.atan2(-b2, a2)),
    )


def compute_rao(
    geometry: PlaningHullGeometry,
    speed: float,
    wave_freq: float,
    wave_steepness: float,
    n_strips: int = 20,
    dt: float = 0.005,
    n_periods: int = 10,
    mass_kg: Optional[float] = None,
    iyy_kg_m2: Optional[float] = None,
) -> PlaningRAO:
    """
    Compute heave and pitch RAOs for a planing hull in regular head seas.

    Runs RK4 with at least three wave periods of startup and enough
    time for both transient envelopes to fall below exp(-12). Amplitudes and phases come from a least-squares
    harmonic fit at the encounter frequency over whole encounter periods of the
    remaining window; see ``_harmonics``.

    Parameters
    ----------
    geometry : PlaningHullGeometry
        Hull principal dimensions.
    speed : float
        Forward speed [m/s].
    wave_freq : float
        Wave frequency [rad/s].
    wave_steepness : float
        Wave steepness epsilon = k * H/2. Zero → linear (no excitation).
    n_strips : int
        Number of hull strips. Default 20.
    dt : float
        RK4 time step [s]. Default 0.005.
    n_periods : int
        Number of wave periods to integrate. Default 10.
    mass_kg, iyy_kg_m2 : float, optional
        Displacement mass and pitch inertia; estimated when omitted.

    Returns
    -------
    PlaningRAO
        RAO amplitudes and phase angles. ``assumptions`` names each value that
        was estimated or fixed.
    """
    _validate_rao_inputs(
        speed, wave_freq, wave_steepness, n_strips, dt, n_periods
    )

    solver = PlaningMotionSolver(
        geometry, dt=dt, n_strips=n_strips, mass_kg=mass_kg, iyy_kg_m2=iyy_kg_m2
    )

    # Handle zero steepness: trivial zero-response solution
    if wave_steepness == 0.0:
        return PlaningRAO(
            heave_rao=0.0,
            pitch_rao=0.0,
            heave_phase=0.0,
            pitch_phase=0.0,
            second_harmonic_heave=0.0,
            assumptions=solver.assumptions,
        )

    k = wave_freq * wave_freq / G
    wave_amp = wave_steepness / k
    wave_period = 2.0 * math.pi / wave_freq

    omega_e = wave_freq + k * speed
    if 2 * omega_e * dt >= math.pi:
        raise ValueError("dt must resolve the second encounter harmonic below Nyquist")
    # Damped free response envelope exp(-b*t/(2*m)) for both modes.
    a33, a55 = solver._total_added_mass()
    _, _, b33, b55 = solver._restoring_coefficients()
    decay_time = max(2*(solver._mass+a33)/b33, 2*(solver._iyy+a55)/b55)
    n_skip = math.ceil(max(3 * wave_period, 12 * decay_time) / dt)
    t_total = n_skip * dt + (n_periods - 3) * wave_period

    t_arr, heave_arr, pitch_arr = solver.integrate(
        speed=speed,
        wave_freq=wave_freq,
        wave_steepness=wave_steepness,
        t_total=t_total,
    )

    heave_ss = heave_arr[n_skip:]
    pitch_ss = pitch_arr[n_skip:]

    samples = int(round(_whole_periods(len(heave_ss), dt, omega_e) / dt))
    if samples < 5:
        # A zero RAO here would be indistinguishable from a computed
        # response (PS-13); the window is reported as not evaluated.
        raise ValueError(
            f"steady-state window has {len(heave_ss)} samples, {samples} of them in "
            "whole encounter periods (< 5), after transient decay; "
            "increase n_periods or reduce dt"
        )

    t_ss = t_arr[n_skip:][:samples]
    (heave_amp1, heave_phase), (heave_amp2, _) = _harmonics(
        t_ss, heave_ss[:samples], omega_e
    )
    (pitch_amp1, pitch_phase), _ = _harmonics(t_ss, pitch_ss[:samples], omega_e)

    # Non-dimensionalise
    heave_rao = heave_amp1 / wave_amp
    pitch_rao = pitch_amp1 / (k * wave_amp) if (k * wave_amp) > 0.0 else 0.0
    sh2 = heave_amp2 / wave_amp

    return PlaningRAO(
        heave_rao=float(heave_rao),
        pitch_rao=float(pitch_rao),
        heave_phase=float(heave_phase),
        pitch_phase=float(pitch_phase),
        second_harmonic_heave=float(sh2),
    )


def _validate_rao_inputs(
    speed: float,
    wave_freq: float,
    wave_steepness: float,
    n_strips: int,
    dt: float,
    n_periods: int,
) -> None:
    """Reject compute_rao inputs outside the solver domain (PS-13, PS-14)."""

    _validate_motion_inputs(speed, wave_freq, wave_steepness, dt)
    for name, value in (("n_strips", n_strips), ("n_periods", n_periods)):
        if isinstance(value, bool) or not isinstance(value, (int, np.integer)):
            raise TypeError(f"{name} must be an integer, got {value!r}")
    if n_strips < 1:
        raise ValueError(f"n_strips must be >= 1, got {n_strips}")
    if n_periods <= 3:
        raise ValueError(f"n_periods must exceed 3, got {n_periods}")


def _validate_motion_inputs(speed, wave_freq, wave_steepness, dt):
    def _finite(name: str, value) -> float:
        if isinstance(value, (bool, np.bool_)):
            raise TypeError(f"{name} must be a real number, got {value!r}")
        try:
            value = float(value)
        except (TypeError, ValueError) as exc:
            raise TypeError(f"{name} must be a real number, got {value!r}") from exc
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")
        return value

    if _finite("speed", speed) < 0.0:
        raise ValueError(f"speed must be >= 0, got {speed}")
    if _finite("wave_freq", wave_freq) <= 0.0:
        raise ValueError(f"wave_freq must be positive, got {wave_freq}")
    if _finite("wave_steepness", wave_steepness) < 0.0:
        raise ValueError(
            f"wave_steepness must be >= 0 (k*a of a regular wave), got {wave_steepness}"
        )
    if _finite("dt", dt) <= 0.0:
        raise ValueError(f"dt must be positive, got {dt}")

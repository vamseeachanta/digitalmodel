"""Time-domain IRF path for motion reconstruction (digitalmodel #1358).

The wave-to-motion impulse response function (IRF) of one DOF is the inverse
Fourier transform of its RAO. Under the cosine / ``e^{+i w t}`` convention of
:mod:`.reconstruct`, with ``H(-w) = conj(H(w))``::

    h(tau) = (1/pi) * integral_0^omega_max Re[H(w) * exp(i*w*tau)] dw
    x(t)   = integral h(tau) * eta_asset(t - tau) dtau

``eta_asset`` is the incident elevation propagated to the asset. A
wave-excitation IRF is in general non-causal, so ``h`` is kept on
``[-tau_max, tau_max]`` and a motion value is issued only where that whole
window lies inside the predictable zone (fail-closed). A regular wave gives
back ``a*|H|*cos(w*t + phi + arg H)``, the frequency-domain result.

A short-crested (directionally spread) sea is handled by linear
superposition: the components are grouped by heading, each group's asset
elevation is convolved with the IRF built at that heading, and the results
are summed. The Cummins radiation-memory equation (added mass at infinite
frequency and retardation kernel) is in :mod:`.cummins`.

Fail-closed accuracy check (#7036 after-merge read). Cutting ``h`` to the
window, sampling it at ``dt`` and summing over a finite band all change the
transfer that the discrete convolution applies. For a component at ``w`` that
transfer is exactly ``D(w) = dt * sum_j h_j * exp(-1j*w*tau_j)``.
:func:`reconstruct_motion_irf` computes ``D`` at every forecast component and
raises ``ValueError`` when ``|D - H| > transfer_tol * |H|`` at that frequency,
so a lightly damped resonance whose ``h`` has not decayed within ``tau_max``
is refused. The band is also
checked up front: ``dt <= pi/omega_max`` (no aliasing), every component
``omega < omega_max - pi/tau_max`` (inside the band by one window
resolution) and ``omega_max/(n_omega - 1) < pi/tau_max`` (the frequency sum
does not repeat ``h`` inside the window).
"""

from __future__ import annotations

from typing import Sequence, Tuple

import numpy as np

from digitalmodel.common import validate

from .models import DOF_NAMES, MotionForecast, WaveForecast
from .reconstruct import wavenumber


def _count(name: str, value: object) -> int:
    """An integer >= 2 (Python or NumPy integer; booleans refused)."""
    number = validate.positive(name, value)
    if isinstance(value, (float, np.floating)) or number != int(number) or number < 2:
        raise ValueError(f"{name} must be an integer >= 2, got {value!r}")
    return int(number)


def _dof_name(dof: object) -> str:
    if not isinstance(dof, str) or dof not in DOF_NAMES:
        raise ValueError(f"unknown dof {dof!r}; expected one of {DOF_NAMES}")
    return dof


def _check_omega_step(omega_max: float, n_omega: int, half_window: float) -> None:
    """Refuse a frequency step whose period 2*pi/domega is <= the window 2*T."""
    domega = omega_max / (n_omega - 1)
    if domega >= np.pi / half_window:
        raise ValueError(
            f"omega_max/(n_omega - 1) = {domega:.6g} rad/s must be below "
            f"pi/tau_max = {np.pi / half_window:.6g} rad/s; raise n_omega above "
            f"{int(np.floor(omega_max * half_window / np.pi)) + 1}")


def motion_irf(
    rao, dof: str, *, tau_max: float, dtau: float, heading: float = 0.0,
    omega_max: float = 6.0, n_omega: int = 6001,
) -> Tuple[np.ndarray, np.ndarray]:
    """Wave-to-motion IRF ``h(tau)`` of one DOF on ``[-tau_max, tau_max]``.

    Accepted input: ``tau_max``, ``dtau`` and ``omega_max`` finite and > 0;
    ``heading`` finite (deg, going-to); ``n_omega`` an integer >= 2 with
    ``omega_max/(n_omega - 1) < pi/T``, where ``T = round(tau_max/dtau)*dtau``
    is the window half-width actually used (otherwise the frequency sum
    repeats ``h`` with a period shorter than the window, ``ValueError``);
    ``dof`` one of ``DOF_NAMES``. ``rao.H`` must return finite values on
    ``[0, omega_max]``; the RAO is treated as zero above ``omega_max``.
    Returns ``(tau, h)`` with ``h`` in motion units per metre per second;
    ``tau`` runs over ``[-T, T]``, which can differ from ``tau_max`` by up to
    ``dtau/2``.
    """
    _dof_name(dof)
    tau_max = validate.positive("tau_max", tau_max)
    dtau = validate.positive("dtau", dtau)
    omega_max = validate.positive("omega_max", omega_max)
    heading = validate.finite("heading", heading)
    n_omega = _count("n_omega", n_omega)
    m = int(round(tau_max / dtau))
    if m < 1:
        raise ValueError("tau_max must be at least one dtau")
    _check_omega_step(omega_max, n_omega, m * dtau)
    tau = dtau * np.arange(-m, m + 1)
    w = np.linspace(0.0, omega_max, n_omega)
    H = np.array([complex(rao.H(dof, float(wi), heading)) for wi in w])
    if not np.all(np.isfinite(H)):
        raise ValueError(f"RAO for {dof} must be finite on [0, omega_max]")
    weights = np.full(n_omega, w[1] - w[0])  # trapezoid rule
    weights[[0, -1]] *= 0.5
    kernel = np.real(np.exp(1j * np.outer(tau, w)) * (H * weights)[None, :])
    return tau, kernel.sum(axis=1) / np.pi


def reconstruct_motion_irf(
    forecast: WaveForecast, rao, *, asset_location: Sequence[float] = (0.0, 0.0),
    dt: float = 0.2, tau_max: float = 60.0, omega_max: float = 6.0,
    n_omega: int = 6001, dofs: Sequence[str] = ("heave",),
    transfer_tol: float = 0.01,
) -> MotionForecast:
    """Reconstruct motion by convolving the asset elevation with the IRF.

    Accepted input (every check runs before any work, also for ``dofs=()``):

    - ``forecast``: at least one component; ``origin_time`` finite (s);
      ``horizon`` finite and > 0 (s); ``phase_reference_location`` two finite
      numbers (m); component ``omega`` finite, >= 0 and below
      ``omega_max - pi/T`` (rad/s), ``amplitude``, ``phase`` and ``heading``
      finite; ``water_depth`` as in :func:`.reconstruct.wavenumber`.
    - ``asset_location``: two finite numbers (m).
    - ``dt``: finite, > 0 and <= ``pi/omega_max`` (s, Nyquist).
    - ``tau_max``, ``omega_max``, ``n_omega``: as in :func:`motion_irf`, with
      ``T = round(tau_max/dt)*dt`` the window half-width used.
    - ``dofs``: a list or tuple of distinct ``DOF_NAMES`` entries.
    - ``transfer_tol``: in (0, 1]. For every DOF and heading the discrete
      transfer ``D(w_i) = dt * sum_j h_j exp(-1j*w_i*tau_j)`` of the sampled,
      windowed IRF must satisfy ``|D(w_i) - H(w_i)| <= transfer_tol *
      |H(w_i)|`` at every component ``w_i`` of that heading, or
      ``ValueError`` is raised (fail-closed: an IRF that has not decayed
      within ``tau_max``, as at a lightly damped resonance, would return a
      motion that is too low).

    Booleans, NumPy booleans, masked entries, NaN, None, timedelta, datetime,
    complex values and text are refused. Output times run from
    ``origin_time + T`` to ``origin_time + (n-1)*dt - T`` with
    ``n = floor(horizon/dt) + 1``; a horizon too short for that raises
    ``ValueError``. ``metadata["transfer_error"]`` is the largest
    ``|D - H| / |H|`` found. A zero RAO requires an exactly zero discrete
    transfer and contributes zero error.
    """
    dt = validate.positive("dt", dt)
    tau_max = validate.positive("tau_max", tau_max)
    omega_max = validate.positive("omega_max", omega_max)
    n_omega = _count("n_omega", n_omega)
    transfer_tol = validate.in_range("transfer_tol", transfer_tol, 0.0, 1.0,
                                     low_inclusive=False)
    if isinstance(dofs, (str, bytes)) or not isinstance(dofs, (list, tuple)):
        raise TypeError(f"dofs must be a list or tuple of DOF names, got {dofs!r}")
    dofs = tuple(_dof_name(d) for d in dofs)
    if len(set(dofs)) != len(dofs):
        # A repeated DOF summed into one key gave twice the motion (#7107 F25).
        raise ValueError(f"dofs must be distinct, got {dofs}")
    loc = validate.finite_values("asset_location", asset_location)
    if loc.shape != (2,):
        raise ValueError(f"asset_location must be (x, y), got {asset_location!r}")
    if not forecast.components:
        raise ValueError("forecast has no wave components")
    t0 = validate.finite("origin_time", forecast.origin_time)
    horizon = validate.positive("horizon", forecast.horizon)
    ref = validate.finite_values("phase_reference_location",
                                 forecast.phase_reference_location)
    if ref.shape != (2,):
        raise ValueError("phase_reference_location must be (x, y), got "
                         f"{forecast.phase_reference_location!r}")
    comps = [
        (validate.non_negative("component omega", c.omega),)
        + tuple(validate.finite(f"component {f}", getattr(c, f))
                for f in ("amplitude", "phase", "heading"))
        for c in forecast.components
    ]
    if dt > np.pi / omega_max:
        raise ValueError(f"dt = {dt} s must be <= pi/omega_max = {np.pi / omega_max:.6g} s; "
                         "a coarser step aliases RAO content above the Nyquist frequency")
    n = int(np.floor(horizon / dt + 1e-9)) + 1
    m = int(round(tau_max / dt))
    if m < 1:
        raise ValueError("tau_max must be at least one dt")
    half = m * dt
    _check_omega_step(omega_max, n_omega, half)
    w_top = max(c[0] for c in comps)
    if w_top >= omega_max - np.pi / half:
        raise ValueError(
            f"component omega {w_top} rad/s must be below omega_max - pi/tau_max = "
            f"{omega_max - np.pi / half:.6g} rad/s; raise omega_max")
    if n < 2 * m + 1:
        raise ValueError(f"horizon {horizon} s is shorter than the IRF window "
                         f"2*tau_max = {2 * half} s inside the predictable zone")
    t = t0 + dt * np.arange(n)
    headings = sorted({c[3] for c in comps})
    out = {d: np.zeros(n - 2 * m) for d in dofs}
    worst = 0.0
    for heading in headings:
        brad = np.deg2rad(heading)
        proj = np.cos(brad) * (loc[0] - ref[0]) + np.sin(brad) * (loc[1] - ref[1])
        group = [c for c in comps if c[3] == heading]
        eta = np.zeros(n)
        for omega, amp, phase, _ in group:
            k = wavenumber(omega, forecast.water_depth)
            eta += amp * np.cos(omega * t + phase - k * proj)
        w_i = np.array([c[0] for c in group])
        for d in dofs:
            tau, h = motion_irf(rao, d, tau_max=half, dtau=dt, heading=heading,
                                omega_max=omega_max, n_omega=n_omega)
            H_i = np.array([complex(rao.H(d, float(w), heading)) for w in w_i])
            D_i = dt * (np.exp(-1j * np.outer(w_i, tau)) @ h)
            scale = np.abs(H_i)
            delta = np.abs(D_i - H_i)
            # A zero RAO permits no leakage from other frequencies.
            relative = np.divide(delta, scale, where=scale != 0,
                                 out=np.where(delta == 0, 0.0, np.inf))
            j = int(np.argmax(relative))
            err = float(relative[j])
            if not np.isfinite(err) or err > transfer_tol:
                raise ValueError(
                    f"IRF for {d} at heading {heading} deg misses the RAO: at "
                    f"omega = {w_i[j]} rad/s the discrete transfer is {D_i[j]:.6g} "
                    f"against H = {H_i[j]:.6g} (error ratio "
                    f"{err:.4g} exceeds {transfer_tol}); raise tau_max (h has "
                    "not decayed within the window), n_omega or omega_max, or lower dt")
            worst = max(worst, err)
            out[d] += np.convolve(eta, h, mode="valid") * dt
    return MotionForecast(
        t=t[m:n - m], dof=out, origin_time=t0, horizon=horizon,
        metadata={"method": "irf", "tau_max": half,
                  "asset_location": (float(loc[0]), float(loc[1])),
                  "n_components": len(comps), "headings": tuple(headings),
                  "transfer_tol": transfer_tol, "transfer_error": worst},
    )

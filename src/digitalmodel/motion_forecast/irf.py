"""Time-domain IRF path for motion reconstruction (digitalmodel #1358).

The wave-to-motion impulse response function (IRF) of one DOF is the inverse
Fourier transform of its RAO. Under the cosine / ``e^{+i w t}`` convention of
:mod:`.reconstruct`, with ``H(-w) = conj(H(w))``::

    h(tau) = (1/pi) * integral_0^omega_max Re[H(w) * exp(i*w*tau)] dw
    x(t)   = integral h(tau) * eta_asset(t - tau) dtau

``eta_asset`` is the incident elevation propagated to the asset. A
wave-excitation IRF is in general non-causal, so ``h`` is kept on ``[-T, T]``
with sampled half-width ``T = round(tau_max / dt) * dt``. A motion value is
issued only where that whole window lies inside the predictable zone.
A regular wave gives ``a*|H|*cos(w*t + phi + arg H)``, the frequency-domain
result.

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
raises ``ValueError`` when ``|D - H| > transfer_tol * max|H|`` (max over that
heading's components). This catches a lightly damped resonance whose
``h`` has not decayed within ``T``. To prevent aliasing, ``dt <= pi/omega_max``.
Every component must satisfy ``omega < omega_max - pi/T`` to stay one
window resolution inside the band. The frequency step must satisfy
``omega_max/(n_omega - 1) < pi/T`` so the sum cannot repeat ``h`` inside
the window.
"""

from __future__ import annotations

from typing import Sequence, Tuple

import numpy as np

from digitalmodel.common import validate

from .models import MotionForecast, WaveForecast
from .rao_adapter import _dof_name
from .reconstruct import wavenumber


def _count(name: str, value: object) -> int:
    """Accept a Python or NumPy integer >= 2, excluding booleans and time values."""
    validate.positive(name, value)
    if not isinstance(value, (int, np.integer)) or value < 2:
        raise ValueError(f"{name} must be an integer >= 2, got {value!r}")
    return int(value)


def _check_omega_step(omega_max: float, n_omega: int, half_window: float) -> int:
    """Return the integer count >= 2 if the repeat period exceeds 2*T.

    The upper frequency (rad/s) and sampled half-window T (s) must be
    positive finite real scalars.
    """
    omega_max = validate.positive("omega_max", omega_max)
    half_window = validate.positive("half_window", half_window)
    n_omega = _count("n_omega", n_omega)
    domega = omega_max / (n_omega - 1)
    if domega >= np.pi / half_window:
        raise ValueError(
            f"omega_max/(n_omega - 1) = {domega} rad/s must be below "
            f"pi/T = {np.pi / half_window} rad/s for T = {half_window} s. Raise n_omega above "
            f"{int(np.floor(omega_max * half_window / np.pi)) + 1}")
    return n_omega


def motion_irf(
    rao, dof: str, *, tau_max: float, dtau: float, heading: float = 0.0,
    omega_max: float = 6.0, n_omega: int = 6001,
) -> Tuple[np.ndarray, np.ndarray]:
    """Wave-to-motion IRF ``h(tau)`` of one DOF on ``[-T, T]``.

    ``tau_max`` and ``dtau`` (s) and ``omega_max`` (rad/s) must be positive
    finite real scalars. ``heading`` is a finite real angle (deg, going-to)
    and ``dof`` is one of ``DOF_NAMES``. The sampled half-width
    ``T = round(tau_max / dtau) * dtau`` must span at least one step.
    ``n_omega`` is a Python or NumPy integer >= 2 with
    ``omega_max/(n_omega - 1) < pi/T``.
    ``rao.H`` must return unmasked finite real or complex scalars on
    ``[0, omega_max]``. The RAO is treated as zero above ``omega_max``.
    Returns ``(tau, h)`` with ``h`` in motion units per metre per second;
    ``tau`` runs over ``[-T, T]``, which can differ from ``tau_max`` by up to
    ``dtau/2``.
    """
    _dof_name(dof)
    if not callable(getattr(rao, "H", None)):
        raise TypeError("rao.H must be callable")
    tau_max = validate.positive("tau_max", tau_max)
    dtau = validate.positive("dtau", dtau)
    omega_max = validate.positive("omega_max", omega_max)
    heading = validate.finite("heading", heading)
    m = int(round(tau_max / dtau))
    if m < 1:
        raise ValueError("tau_max must round to at least one dtau")
    n_omega = _check_omega_step(omega_max, n_omega, m * dtau)
    tau = dtau * np.arange(-m, m + 1)
    w = np.linspace(0.0, omega_max, n_omega)
    H = np.empty(n_omega, dtype=complex)
    name = f"RAO for {dof}"
    for j, wi in enumerate(w):
        response = rao.H(dof, float(wi), heading)
        # A complex cast or array assignment can read a masked backing value.
        if np.ma.is_masked(response):
            raise ValueError(f"{name} is masked at {wi} rad/s")
        if np.iscomplexobj(response) and np.ndim(response) == 0:
            H[j] = complex(validate.finite(name, response.real), validate.finite(name, response.imag))
        else:
            H[j] = validate.finite(name, response)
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

    The input domains below also apply for ``dofs=()``.

    - ``forecast``: at least one component; ``origin_time`` finite (s);
      ``horizon`` finite and > 0 (s); ``phase_reference_location`` two finite
      numbers (m); component ``omega`` finite, >= 0 and below
      ``omega_max - pi/T`` (rad/s), ``amplitude``, ``phase`` and ``heading``
      finite. ``water_depth`` is positive (m), with ``None`` or positive infinity
      denoting deep water.
    - ``rao.H`` must return unmasked finite real or complex scalars at
      both the quadrature nodes and the forecast frequencies.
    - ``asset_location``: two finite numbers (m).
    - ``dt``: finite, > 0 and <= ``pi/omega_max`` (s, Nyquist).
    - ``tau_max``, ``omega_max``, ``n_omega``: as in :func:`motion_irf`, with
      ``T = round(tau_max/dt)*dt`` the window half-width used.
    - ``dofs``: a list or tuple of distinct ``DOF_NAMES`` entries.
    - ``transfer_tol``: in (0, 1]. For every DOF and heading the discrete
      transfer ``D(w_i) = dt * sum_j h_j exp(-1j*w_i*tau_j)`` of the sampled,
      windowed IRF must satisfy ``|D(w_i) - H(w_i)| <= transfer_tol *
      max_i |H(w_i)|`` at every component ``w_i`` of that heading, or
      ``ValueError`` is raised (fail-closed: an IRF that has not decayed
      within ``T``, as at a lightly damped resonance, would return a
      motion that is too low).

    Real numeric inputs exclude booleans, masked entries, NaN, time values,
    complex values and text. Output times run from
    ``origin_time + T`` to ``origin_time + (n-1)*dt - T`` with
    ``n = floor(horizon/dt) + 1``; a horizon too short for that raises
    ``ValueError``. ``metadata["transfer_error"]`` is the largest
    ``|D - H| / max|H|`` found.
    """
    dt = validate.positive("dt", dt)
    tau_max = validate.positive("tau_max", tau_max)
    omega_max = validate.positive("omega_max", omega_max)
    if not callable(getattr(rao, "H", None)):
        raise TypeError("rao.H must be callable")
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
    if not getattr(forecast, "components", None):
        raise ValueError("forecast has no wave components")
    t0 = validate.finite("origin_time", forecast.origin_time)
    horizon = validate.positive("horizon", forecast.horizon)
    depth = forecast.water_depth
    if depth is not None:
        depth = validate.real("water_depth", depth)
        if depth != np.inf:
            depth = validate.positive("water_depth", depth)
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
        raise ValueError("tau_max must round to at least one dt")
    half = m * dt
    n_omega = _check_omega_step(omega_max, n_omega, half)
    w_top = max(c[0] for c in comps)
    if w_top >= omega_max - np.pi / half:
        raise ValueError(
            f"component omega {w_top} rad/s must be below omega_max - pi/T = "
            f"{omega_max - np.pi / half} rad/s for T = {half} s. Raise omega_max")
    if n < 2 * m + 1:
        raise ValueError(f"horizon {horizon} s is shorter than the IRF window "
                         f"2*T = {2 * half} s inside the predictable zone")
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
            k = wavenumber(omega, depth)
            eta += amp * np.cos(omega * t + phase - k * proj)
        w_i = np.array([c[0] for c in group])
        for d in dofs:
            tau, h = motion_irf(rao, d, tau_max=half, dtau=dt, heading=heading,
                                omega_max=omega_max, n_omega=n_omega)
            H_i = np.empty(w_i.size, dtype=complex)
            name = f"RAO for {d}"
            for j, w in enumerate(w_i):
                response = rao.H(d, float(w), heading)
                if np.ma.is_masked(response):
                    raise ValueError(f"{name} is masked at {w} rad/s")
                if np.iscomplexobj(response) and np.ndim(response) == 0:
                    H_i[j] = complex(validate.finite(name, response.real),
                                     validate.finite(name, response.imag))
                else:
                    H_i[j] = validate.finite(name, response)
            D_i = dt * (np.exp(-1j * np.outer(w_i, tau)) @ h)
            scale = float(np.max(np.abs(H_i)))
            err = float(np.max(np.abs(D_i - H_i)))
            if not np.isfinite(err) or err > transfer_tol * scale:
                j = int(np.argmax(np.abs(D_i - H_i)))
                raise ValueError(
                    f"IRF for {d} at heading {heading} deg misses the RAO: at "
                    f"omega = {w_i[j]} rad/s the discrete transfer is {D_i[j]:.6g} "
                    f"against H = {H_i[j]:.6g} (error {err:.4g} > {transfer_tol} * "
                    f"max|H| = {transfer_tol * scale:.4g}); raise tau_max (h has "
                    "not decayed within the window), n_omega or omega_max, or lower dt")
            if scale > 0:
                worst = max(worst, err / scale)
            out[d] += np.convolve(eta, h, mode="valid") * dt
    return MotionForecast(
        t=t[m:n - m], dof=out, origin_time=t0, horizon=horizon,
        metadata={"method": "irf", "tau_max": half,
                  "asset_location": (float(loc[0]), float(loc[1])),
                  "n_components": len(comps), "headings": tuple(headings),
                  "transfer_tol": transfer_tol, "transfer_error": worst},
    )

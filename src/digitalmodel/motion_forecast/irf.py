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
frequency and retardation kernel) is not part of this module.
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


def motion_irf(
    rao, dof: str, *, tau_max: float, dtau: float, heading: float = 0.0,
    omega_max: float = 6.0, n_omega: int = 6001,
) -> Tuple[np.ndarray, np.ndarray]:
    """Wave-to-motion IRF ``h(tau)`` of one DOF on ``[-tau_max, tau_max]``.

    Accepted input: ``tau_max``, ``dtau`` and ``omega_max`` finite and > 0;
    ``heading`` finite (deg, going-to); ``n_omega`` an integer >= 2; ``dof``
    one of ``DOF_NAMES``. ``rao.H`` must return finite values on
    ``[0, omega_max]``; the RAO is treated as zero above ``omega_max``.
    Returns ``(tau, h)`` with ``h`` in motion units per metre per second.
    """
    if dof not in DOF_NAMES:
        raise ValueError(f"unknown dof {dof!r}; expected one of {DOF_NAMES}")
    tau_max = validate.positive("tau_max", tau_max)
    dtau = validate.positive("dtau", dtau)
    omega_max = validate.positive("omega_max", omega_max)
    heading = validate.finite("heading", heading)
    n_omega = _count("n_omega", n_omega)
    m = int(round(tau_max / dtau))
    if m < 1:
        raise ValueError("tau_max must be at least one dtau")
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
) -> MotionForecast:
    """Reconstruct motion by convolving the asset elevation with the IRF.

    Accepted input: ``forecast`` with finite ``origin_time`` and component
    fields (any number of distinct headings, each with its own IRF) and
    finite ``horizon`` > 0;
    ``asset_location`` two finite numbers (m); ``dt`` > 0 (s); the IRF
    arguments as in :func:`motion_irf`. Output times run from
    ``origin_time + tau_max`` to ``origin_time + horizon - tau_max``; a
    horizon too short for that raises ``ValueError``.
    """
    dt = validate.positive("dt", dt)
    tau_max = validate.positive("tau_max", tau_max)
    loc = validate.finite_values("asset_location", asset_location)
    if loc.shape != (2,):
        raise ValueError(f"asset_location must be (x, y), got {asset_location!r}")
    if not forecast.components:
        raise ValueError("forecast has no wave components")
    t0 = validate.finite("origin_time", forecast.origin_time)
    horizon = validate.positive("horizon", forecast.horizon)
    ref = validate.finite_values("phase_reference_location",
                                 forecast.phase_reference_location)
    comps = [
        tuple(validate.finite(f"component {f}", getattr(c, f))
              for f in ("omega", "amplitude", "phase", "heading"))
        for c in forecast.components
    ]
    n = int(np.floor(horizon / dt + 1e-9)) + 1
    m = int(round(tau_max / dt))
    if n < 2 * m + 1:
        raise ValueError(f"horizon {horizon} s is shorter than the IRF window "
                         f"2*tau_max = {2 * m * dt} s inside the predictable zone")
    t = t0 + dt * np.arange(n)
    headings = sorted({c[3] for c in comps})
    out = {d: np.zeros(n - 2 * m) for d in dofs}
    for heading in headings:
        brad = np.deg2rad(heading)
        proj = np.cos(brad) * (loc[0] - ref[0]) + np.sin(brad) * (loc[1] - ref[1])
        eta = np.zeros(n)
        for omega, amp, phase, b in comps:
            if b != heading:
                continue
            k = wavenumber(validate.non_negative("component omega", omega),
                           forecast.water_depth)
            eta += amp * np.cos(omega * t + phase - k * proj)
        for d in dofs:
            _, h = motion_irf(rao, d, tau_max=m * dt, dtau=dt, heading=heading,
                              omega_max=omega_max, n_omega=n_omega)
            out[d] += np.convolve(eta, h, mode="valid") * dt
    return MotionForecast(
        t=t[m:n - m], dof=out, origin_time=t0, horizon=horizon,
        metadata={"method": "irf", "tau_max": m * dt,
                  "asset_location": (float(loc[0]), float(loc[1])),
                  "n_components": len(comps), "headings": tuple(headings)},
    )

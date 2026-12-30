"""ROV LARS sea-state operability — launch/recover operability window.

A work-class ROV (API 17H) is deployed from a host vessel through its Launch And
Recovery System (LARS). The single dominant constraint on whether an intervention
dive can start (or must be aborted) is the sea state at the splash zone: in the
wave-affected upper water column the LARS / Tether Management System experiences
snatch loads and the ROV experiences excessive excursion. Operators therefore
publish a *limiting significant wave height* ``Hs_limit`` for launch and recovery
based on qualified vessel, equipment and operating procedure evidence.

This module provides the deterministic, public-standard core of that check on the
bounding parameter the standards and operability tables are written in:
significant wave height (the ``seastate_operability`` / ``scatter_operability``
screens below).

An optional **RAO-based response path** (``rao_based_operability``) refines the
screen to the *actual* motion at the ROV deployment point: it reuses the
``motion_forecast`` engine (#1358) to transfer a phased wave forecast through the
vessel RAO and evaluate the vertical velocity at the splash-zone / A-frame point.
It is additive and independent — the Hs screens do not require it.

Single sea-state operability (deterministic screening)
------------------------------------------------------
A LARS operation is operable when the on-site significant wave height stays at or
below the rated limit::

    operable  <=>  Hs <= Hs_limit                                          (1)

The utilisation and the remaining weather margin are::

    utilisation = Hs / Hs_limit                                            (2)
    margin      = Hs_limit - Hs                                            (3)

An optional *weather-forecast allowance* ``alpha`` (the "alpha factor" from the
weather-restricted-operation framework, DNV-ST-N001 / IMCA practice) de-rates the
operational limit to account for forecast uncertainty::

    Hs_oplim = alpha * Hs_limit          (0 < alpha <= 1, default 1.0)      (4)

so the operable test (1) is applied against ``Hs_oplim``.

Scatter-diagram operability (weather-window percentage)
-------------------------------------------------------
Given a wave scatter diagram (each cell a significant wave height with an
occurrence probability), the operability percentage is the probability-weighted
fraction of sea states at or below the operational limit::

    operability_pct = 100 * sum(p_i for Hs_i <= Hs_oplim) / sum(p_i)       (5)

This is the same accept/reject-then-weight reduction used by
``hydrodynamics.seakeeping.operability_analysis`` but expressed directly on Hs so
it is solver-free and deterministic for planning screens. All wave heights are in
metres; ``alpha`` is dimensionless.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Iterable, Mapping, Sequence

from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v


@dataclass(frozen=True)
class SeaStateResult:
    """Outcome of a single-sea-state LARS operability check.

    Attributes
    ----------
    hs:
        On-site significant wave height [m].
    hs_oplim:
        Operational limit after the forecast allowance, ``alpha * hs_limit`` [m].
    utilisation:
        ``hs / hs_oplim`` (<= 1.0 means operable).
    margin:
        ``hs_oplim - hs`` [m] (positive = weather margin remaining).
    operable:
        ``True`` when ``hs <= hs_oplim``.
    """

    hs: float
    hs_oplim: float
    utilisation: float
    margin: float
    operable: bool


def seastate_operability(
    hs: float,
    hs_limit: float,
    alpha: float = 1.0,
) -> SeaStateResult:
    """Check ROV LARS operability for a single sea state (API 17H / IMCA R 004).

    Parameters
    ----------
    hs:
        On-site significant wave height [m], must be >= 0.
    hs_limit:
        Rated limiting significant wave height for the LARS launch/recovery [m],
        must be > 0.
    alpha:
        Weather-forecast allowance / alpha factor (0 < alpha <= 1, default 1.0).
        The operational limit is ``alpha * hs_limit`` (eq. 4).

    Returns
    -------
    SeaStateResult

    Raises
    ------
    ValueError
        On a non-finite input (an infinite ``hs_limit`` made every sea state
        operable, #7988 F1), negative ``hs``, non-positive ``hs_limit``, or
        ``alpha`` outside (0, 1].
    """
    hs = _v.finite("hs", hs)
    hs_limit = _v.finite("hs_limit", hs_limit)
    alpha = _v.finite("alpha", alpha)
    if hs < 0.0:
        raise ValueError(f"hs must be >= 0, got {hs!r}")
    if hs_limit <= 0.0:
        raise ValueError(f"hs_limit must be > 0, got {hs_limit!r}")
    if not (0.0 < alpha <= 1.0):
        raise ValueError(f"alpha must be in (0, 1], got {alpha!r}")

    hs_oplim = alpha * hs_limit                  # eq. (4)
    utilisation = hs / hs_oplim                   # eq. (2)
    margin = hs_oplim - hs                        # eq. (3)
    operable = within_limit(hs, hs_oplim)                     # eq. (1)

    return SeaStateResult(
        hs=hs,
        hs_oplim=hs_oplim,
        utilisation=utilisation,
        margin=margin,
        operable=operable,
    )


@dataclass(frozen=True)
class OperabilityResult:
    """Probability-weighted LARS operability over a wave scatter diagram.

    Attributes
    ----------
    operability_pct:
        Percentage [0-100] of probability-weighted sea states that are operable.
    hs_oplim:
        Operational limit ``alpha * hs_limit`` [m] used for the screen.
    n_operable:
        Number of scatter cells that are operable.
    n_total:
        Number of scatter cells considered.
    """

    operability_pct: float
    hs_oplim: float
    n_operable: int
    n_total: int


def scatter_operability(
    scatter_diagram: Sequence[Mapping[str, float]],
    hs_limit: float,
    alpha: float = 1.0,
) -> OperabilityResult:
    """Probability-weighted LARS operability percentage over a scatter diagram.

    Parameters
    ----------
    scatter_diagram:
        Sequence of cells, each a mapping with keys ``"hs"`` (significant wave
        height [m], >= 0) and ``"probability"`` (occurrence weight, >= 0). Weights
        need not sum to 1; the result is normalised by their sum (eq. 5).
    hs_limit:
        Rated limiting significant wave height [m], must be > 0.
    alpha:
        Weather-forecast allowance (0 < alpha <= 1, default 1.0).

    Returns
    -------
    OperabilityResult

    Raises
    ------
    ValueError
        On non-positive ``hs_limit``, ``alpha`` outside (0, 1], an empty diagram,
        a negative ``hs`` or ``probability``, or a zero total probability.
    """
    hs_limit = _v.non_negative("hs_limit", hs_limit)
    alpha = _v.finite("alpha", alpha)
    if hs_limit <= 0.0:
        raise ValueError(f"hs_limit must be > 0, got {hs_limit!r}")
    if not (0.0 < alpha <= 1.0):
        raise ValueError(f"alpha must be in (0, 1], got {alpha!r}")
    if not scatter_diagram:
        raise ValueError("scatter_diagram must be non-empty")

    hs_oplim = alpha * hs_limit
    operable_weight = 0.0
    total_weight = 0.0
    n_operable = 0
    n_total = 0

    for i, cell in enumerate(scatter_diagram):
        hs = _v.non_negative(f"scatter_diagram[{i}].hs", cell["hs"])
        prob = cell["probability"]
        prob = _v.finite("scatter probability", prob)  # #7988 F2: NaN or inf gave a NaN percentage
        if prob < 0.0:
            raise ValueError(f"scatter probability must be >= 0, got {prob!r}")
        n_total += 1
        total_weight += prob
        if within_limit(hs, hs_oplim):  # same tie rule as seastate_operability (#7988 F3)
            operable_weight += prob
            n_operable += 1

    if total_weight <= 0.0:
        raise ValueError("total scatter probability must be > 0")

    operability_pct = 100.0 * operable_weight / total_weight   # eq. (5)

    return OperabilityResult(
        operability_pct=operability_pct,
        hs_oplim=hs_oplim,
        n_operable=n_operable,
        n_total=n_total,
    )


@dataclass(frozen=True)
class RaoOperabilityResult:
    """RAO-based LARS operability at the ROV deployment point.

    Attributes
    ----------
    v_significant:
        Significant *single* amplitude (2*sigma) of the vertical velocity at the
        deployment point [m/s]. ``velocity_limit`` must be in the same convention.
    v_oplim:
        Operational velocity limit ``alpha * velocity_limit`` [m/s].
    utilisation:
        ``v_significant / v_oplim`` (<= 1.0 means operable).
    margin:
        ``v_oplim - v_significant`` [m/s] (positive = margin remaining).
    operable:
        ``True`` when ``v_significant <= v_oplim``.
    """

    v_significant: float
    v_oplim: float
    utilisation: float
    margin: float
    operable: bool


def rao_based_operability(
    forecast,
    rao,
    *,
    deployment_offset: tuple[float, float, float] = (0.0, 0.0, 0.0),
    velocity_limit: float,
    alpha: float = 1.0,
    dt: float = 0.2,
) -> RaoOperabilityResult:
    """RAO-based LARS operability at the ROV deployment point (response-solver path).

    The refinement the Hs screens above defer to: reuses the ``motion_forecast``
    engine (#1358) to reconstruct vessel motion from a phased ``WaveForecast`` and
    the vessel ``rao``, evaluates the **vertical velocity at the ROV splash-zone /
    A-frame deployment point** (rigid-body lever arm), and compares its significant
    amplitude to a caller-supplied limit. Require qualified evidence for that
    limit. Snatch-load avoidance is not established by a velocity check alone.

    Parameters
    ----------
    forecast:
        A phased ``motion_forecast.WaveForecast`` (or duck-typed equivalent).
    rao:
        A ``motion_forecast`` RAO provider (``AnalyticRAO`` / ``GridRAO``).
    deployment_offset:
        ``(rx, ry, rz)`` [m] of the deployment point on the vessel.
    velocity_limit:
        Rated limiting vertical velocity [m/s], must be > 0, expressed as a
        **significant single amplitude (2*sigma)** to match ``v_significant``.
    alpha:
        Weather-forecast allowance (0 < alpha <= 1, default 1.0), applied as
        ``v_oplim = alpha * velocity_limit`` (same semantics as the Hs path).
    dt:
        Requested grid step [s], finite and positive. Require at least two
        intervals and four per shortest period after rounding the interval
        count. Integrate over the full horizon independently of this grid.

    Require a nonempty forecast with finite real origin, positive horizon,
    finite end time, two reference coordinates and three offset coordinates.
    Frequencies and amplitudes are nonnegative, phases and headings finite.
    Depth is positive and finite in metres, or ``None`` or ``+inf`` for deep
    water. The provider must return finite complex transfer coefficients.
    Boolean, masked, time, complex and text values are invalid for real inputs.

    Returns
    -------
    RaoOperabilityResult

    Raises
    ------
    ValueError
        On non-positive ``velocity_limit``, ``alpha`` outside (0, 1], or a
        time step that does not resolve the highest component frequency.
    """
    import math

    import numpy as np
    from digitalmodel.motion_forecast import (
        WaveComponent, WaveForecast, reconstruct_motion, vertical_motion_at,
    )

    velocity_limit = _v.positive("velocity_limit", velocity_limit)
    alpha = _v.in_range("alpha", alpha, 0.0, 1.0, low_inclusive=False)
    dt = _v.positive("dt", dt)
    if not callable(getattr(rao, "H", None)):
        raise TypeError("rao must provide H(dof, omega, heading)")
    required = ("components", "horizon", "origin_time", "phase_reference_location", "water_depth")
    if not all(hasattr(forecast, field) for field in required):
        raise TypeError("forecast must provide the WaveForecast fields")
    offset = _v.finite_values("deployment_offset", deployment_offset)
    reference = _v.finite_values("phase_reference_location", forecast.phase_reference_location)
    if offset.shape != (3,) or reference.shape != (2,):
        raise ValueError("expected three deployment coordinates and two reference coordinates")
    horizon = _v.positive("forecast horizon", forecast.horizon)
    origin = _v.finite("origin_time", forecast.origin_time)
    _v.finite("end time", origin + horizon)
    depth = forecast.water_depth
    if depth is not None:
        depth = _v.real("water_depth", depth)
        depth = None if depth == math.inf else _v.positive("water_depth", depth)
    components = []
    for c in forecast.components:
        if not all(hasattr(c, field) for field in ("omega", "amplitude", "phase", "heading")):
            raise TypeError("forecast components must provide the WaveComponent fields")
        omega = _v.non_negative("component omega", c.omega)
        amplitude = _v.non_negative("component amplitude", c.amplitude)
        phase = _v.finite("component phase", c.phase)
        heading = _v.finite("component heading", c.heading)
        # Shift the time origin so small quadrature steps survive a large epoch.
        phase += math.remainder(_v.finite("origin phase", omega * origin), math.tau)
        components.append(WaveComponent(omega, amplitude, phase, heading))
    if not components:
        raise ValueError("forecast has no wave components")
    omega_max = max(c.omega for c in components)
    intervals = round(_v.finite("interval count", horizon / dt))
    step = horizon / max(1, intervals)
    if omega_max * step > math.pi / 2:
        raise ValueError(
            f"time step {step!r} s does not resolve omega {omega_max!r} rad/s; "
            f"need step <= pi / (2 * omega) = {math.pi / (2 * omega_max)!r} s"
        )

    if intervals < 2:
        raise ValueError("dt must resolve at least two intervals over the forecast")

    class VelocityRAO:
        def H(self, dof, omega, heading):
            # Differentiate exp(i omega t) before summing the harmonics.
            return 1j * omega * rao.H(dof, omega, heading)

    # Over a quarter-period panel the fastest term in v² spans at most pi
    # radians. Eight-point Gauss-Legendre integrates polynomials through
    # degree 15. Weight the summed velocity before centring to retain beats
    # and the nonzero mean over partial cycles.
    panels = max(1, math.ceil(omega_max * horizon / (math.pi / 2)))
    nodes, weights = np.polynomial.legendre.leggauss(8)
    times = (np.arange(panels)[:, None] + (nodes + 1) / 2) * (horizon / panels)
    waves = WaveForecast(components, horizon, phase_reference_location=tuple(reference),
                         water_depth=depth)
    rates = reconstruct_motion(waves, VelocityRAO(), t_grid=times.ravel(),
                               dofs=("heave", "pitch", "roll"))
    velocity = vertical_motion_at(rates, tuple(offset)).reshape(times.shape)
    mean = np.average(velocity.mean(axis=0), weights=weights)
    variance = np.average(((velocity - mean)**2).mean(axis=0), weights=weights)
    v_significant = _v.finite("significant velocity", 2 * math.sqrt(variance))
    v_oplim = _v.positive("operational velocity limit", alpha * velocity_limit)
    return RaoOperabilityResult(
        v_significant=v_significant,
        v_oplim=v_oplim,
        utilisation=v_significant / v_oplim,
        margin=v_oplim - v_significant,
        operable=within_limit(v_significant, v_oplim),
    )

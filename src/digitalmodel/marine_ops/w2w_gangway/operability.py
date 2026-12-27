"""Significant single-amplitude screening of W2W compensation demand.

Each limit is compared with the significant single amplitude (2 sigma). For a
narrow-band Gaussian response 13.5 % of cycles, exp(-2), exceed that amplitude,
so a passing sea state does not mean that the end stops are never reached.
"""

from dataclasses import dataclass
from math import cos, inf, isfinite, radians, sin, sqrt, tan

import numpy as np

from digitalmodel.citations import Citation, validate_citation
from digitalmodel.hydrodynamics.seakeeping import (
    compute_response_spectrum,
    significant_amplitude,
    spectral_moments,
)
from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
from digitalmodel.marine_ops.envelope_numerics import (
    MAX_EXTRAPOLATED_ENERGY,
    finite_grid,
    spectrum,
)
from digitalmodel.orcaflex.weather_window import ScatterDiagram, analyse_persistence

from .gangway_models import DNV_ST_0358, GangwayEnvelope, _is_boolean
from .relative_motion import RelativeMotionRAO


@dataclass(frozen=True)
class WindowStatistics:
    """Consecutive durations below all applicable operating limits, in hours."""

    mean_window_hours: float
    median_window_hours: float
    p10_window_hours: float
    p90_window_hours: float
    max_window_hours: float
    num_windows: int
    total_hours_below: float


@dataclass(frozen=True)
class PeriodLimit:
    """First envelope crossing over all supplied headings at one peak period.

    ``hs_limit_m`` is where a significant single amplitude reaches its limit.
    """

    tp_s: float
    hs_limit_m: float
    criterion: str | None
    heading_deg: float | None


@dataclass(frozen=True)
class GangwayOperabilityTable:
    hs_bins_m: np.ndarray
    limits: tuple[PeriodLimit, ...]
    operable: np.ndarray  # [Hs, Tp], same order as the input scatter
    operability_pct: float
    persistence: WindowStatistics | None
    citation: Citation


def _weighted_pct(scatter: ScatterDiagram, operable: np.ndarray) -> float:
    """Share of the scatter occurrences (counts or probabilities) that is operable."""
    weights = np.asarray(scatter.get_occurrences(), dtype=float)
    if weights.shape != operable.shape:
        raise ValueError("occurrences must match the Hs/Tp grid")
    total = weights.sum()
    if not np.isfinite(total) or total <= 0 or np.any(weights < 0):
        raise ValueError("occurrences must be finite and nonnegative with positive total")
    return 100.0 * float(weights[operable].sum() / total)


def _window_statistics(operable: np.ndarray, time_step_hours: float) -> WindowStatistics:
    """Persistence of a per-observation verdict.

    The verdict depends on Hs and Tp, so no single Hs threshold expresses it.
    Stopped observations enter the shared persistence analysis as 1 and operable
    ones as 0, with a threshold between the two.
    """
    if not isfinite(time_step_hours) or time_step_hours <= 0:
        raise ValueError("time_step_hours must be finite and positive")
    stopped = np.where(operable, 0.0, 1.0)
    result = analyse_persistence(stopped, hs_limit=0.5, time_step_hours=time_step_hours)
    return WindowStatistics(**result.model_dump(exclude={"hs_limit"}))


def _period_limit(
    tp: float, gangway: GangwayEnvelope, rao: RelativeMotionRAO, gamma: float
) -> PeriodLimit:
    # Linear response scales with Hs. Solve once at Hs = 1 m for each Tp.
    omega, wave, captured = spectrum(WaveSpectra(), 1.0, tp, gamma=gamma)
    # m4 weights the high-frequency response strongly. Include the complete
    # supplied tail and its knots. A non-decaying RAO is bandwidth dependent.
    core = len(omega)
    end = rao.omega_rad_s[-1]
    if end > omega[-1]:
        tail = np.union1d(np.geomspace(omega[-1], end, 4097)[1:],
                          rao.omega_rad_s[rao.omega_rad_s > omega[-1]])
        # Above 8 wp the JONSWAP peak enhancement is unity.
        ratio = omega[-1] / tail
        density = wave[-1] * ratio**5 * np.exp(1.25 * (1 - ratio**4) / 8**4)
        omega = np.r_[omega, tail]
        wave = np.r_[wave, density]
    outside = (omega < rao.omega_rad_s[0]) | (omega > rao.omega_rad_s[-1])

    def amplitude(density, order):
        band = slice(None if order == 4 else core)
        moment = spectral_moments(omega[band], density[band], [order])[order]
        if not np.isfinite(moment):
            raise ValueError("non-finite response moment")
        if outside.any():
            tail = spectral_moments(omega[band], density[band] * outside[band], [order])[order]
            if tail > MAX_EXTRAPOLATED_ENERGY * moment:
                raise ValueError(f"insufficient RAO coverage for Tp={tp:g} s, m{order}")
        return significant_amplitude(moment * captured if order == 4 else moment)

    amplitude(wave, 0)  # Require wave coverage even for zero relative motion.
    best = PeriodLimit(tp, inf, None, None)
    length = gangway.nominal_length_m
    slew = radians(gangway.slew_deg)
    slope = tan(radians(gangway.inclination_deg))
    for column, heading in enumerate(rao.headings_deg):
        def response(transfer):
            return compute_response_spectrum(transfer, wave)

        axial, lateral, heave, pitch = rao.interpolate(omega, column)
        x, y, z = response(axial), response(lateral), response(heave)
        # The ramp spans pedestal to target. Undo the -pitch * length term
        # from the uncompensated tip before evaluating slope to horizontal.
        pedestal_z = heave + length * pitch
        resultant = x + y + z
        vertical = amplitude(z, 0)
        # Bound simultaneous travel by the component 2-sigma amplitudes.
        # Extension reaches (L + H dx)^2 + H^2 (dy^2 + dz^2) = Lmax^2.
        # For angles use the shortest projected reach L - H dx.
        dx, dy, dz = amplitude(x, 0), amplitude(y, 0), amplitude(response(pedestal_z), 0)
        gap = gangway.telescope_max_m**2 - length**2
        extension = length * dx + sqrt((length * dx)**2 + gap * (dx**2 + dy**2 + dz**2))
        checks = (
            ("telescope", dx, length - gangway.telescope_min_m),
            ("telescope", extension, gap),
            ("slew", dy * cos(slew) + dx * sin(slew), length * sin(slew)),
            ("heave", vertical, gangway.heave_comp_m),
            ("inclination", dz + dx * slope, length * slope),
            ("velocity", amplitude(resultant, 2), gangway.max_velocity_mps),
            ("acceleration", amplitude(resultant, 4), gangway.max_acceleration_mps2),
        )
        for name, demand, capacity in checks:
            if demand > 0 and capacity / demand < best.hs_limit_m:
                best = PeriodLimit(tp, capacity / demand, name, float(heading))
    return best


def gangway_operability_table(
    scatter_diagram: ScatterDiagram,
    gangway: GangwayEnvelope,
    relative_rao: RelativeMotionRAO,
    *,
    hs_timeseries: np.ndarray | None = None,
    tp_timeseries: np.ndarray | None = None,
    time_step_hours: float = 3.0,
    gamma: float = 3.3,
) -> GangwayOperabilityTable:
    """Evaluate scatter upper edges and optionally paired, equally spaced records.

    All supplied headings and criteria must pass. Treat a crossing as a stop
    (including reaching an operational telescope limit, DNV-ST-0358 §6.3.2.2),
    so both the scatter and the records pass only strictly below the crossing.
    Persistence uses actual observation periods, independent of scatter bins.
    ``gamma`` is the JONSWAP peak enhancement factor for every period.
    """
    validate_citation(DNV_ST_0358)
    for name, value in (("gamma", gamma), ("time_step_hours", time_step_hours)):
        if _is_boolean(value):
            raise ValueError(f"{name} must be a number, not a boolean")
    hs = finite_grid(scatter_diagram.hs_bins, "Hs bins")
    tp = finite_grid(scatter_diagram.tp_bins, "Tp bins", positive_values=True)
    if np.any(hs < 0) or np.any(np.diff(hs) <= 0) or np.any(np.diff(tp) <= 0):
        raise ValueError(
            "Hs must be nonnegative and both bin grids strictly increasing"
        )

    cache: dict[float, PeriodLimit] = {}

    def limit(period: float) -> PeriodLimit:
        if period not in cache:
            cache[period] = _period_limit(float(period), gangway, relative_rao, gamma)
        return cache[period]

    limits = tuple(limit(t) for t in tp)
    # Strict: reaching the telescope limit is a stop, DNV-ST-0358 6.3.2.2.
    def below(heights, crossings):
        return (heights < crossings) & ~np.isclose(heights, crossings, rtol=1e-12, atol=0)

    operable = below(hs[:, None], [p.hs_limit_m for p in limits])
    pct = _weighted_pct(scatter_diagram, operable)
    persistence = None
    if hs_timeseries is not None or tp_timeseries is not None:
        heights = finite_grid(hs_timeseries, "Hs timeseries")
        periods = finite_grid(tp_timeseries, "Tp timeseries", positive_values=True)
        if len(heights) != len(periods) or np.any(heights < 0):
            raise ValueError("paired Hs/Tp observations required with nonnegative Hs")
        mask = below(heights, [limit(t).hs_limit_m for t in periods])
        persistence = _window_statistics(mask, time_step_hours)
    return GangwayOperabilityTable(hs, limits, operable, pct, persistence, DNV_ST_0358)

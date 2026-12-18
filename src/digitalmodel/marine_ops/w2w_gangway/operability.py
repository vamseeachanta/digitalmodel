"""Significant single-amplitude screening of W2W compensation demand."""

from dataclasses import dataclass
from math import inf, radians, sin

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
from digitalmodel.orcaflex.weather_window import (
    ScatterDiagram,
    WindowStatistics,
    analyse_window_mask,
)

from .gangway_models import DNV_ST_0358, GangwayEnvelope
from .relative_motion import RelativeMotionRAO


@dataclass(frozen=True)
class PeriodLimit:
    """First 2σ envelope crossing over supplied headings at one peak period.

    For narrow-band Gaussian response, 13.5% of cycle amplitudes exceed 2σ.
    This statistic does not bound extreme excursions over an exposure.
    """

    tp_s: float
    hs_limit_significant_m: float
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


def _period_limit(
    tp: float, gangway: GangwayEnvelope, rao: RelativeMotionRAO
) -> PeriodLimit:
    # Linear response scales with Hs. Solve once at Hs = 1 m for each Tp.
    omega, wave, _ = spectrum(WaveSpectra(), 1.0, tp, gamma=3.3)
    outside = (omega < rao.omega_rad_s[0]) | (omega > rao.omega_rad_s[-1])

    def amplitude(density, order):
        moment = spectral_moments(omega, density, [order])[order]
        if not np.isfinite(moment):
            raise ValueError("non-finite response moment")
        if outside.any():
            tail = spectral_moments(omega, density * outside, [order])[order]
            if tail > MAX_EXTRAPOLATED_ENERGY * moment:
                raise ValueError(f"insufficient RAO coverage for Tp={tp:g} s, m{order}")
        return significant_amplitude(moment)

    amplitude(wave, 0)  # Require wave coverage even for zero relative motion.
    best = PeriodLimit(tp, inf, None, None)
    length = gangway.nominal_length_m
    stroke = min(length - gangway.telescope_min_m, gangway.telescope_max_m - length)
    for column, heading in enumerate(rao.headings_deg):
        # Interpolate real and imaginary parts together across phase wraps.
        def response(transfer):
            interpolated = np.interp(omega, rao.omega_rad_s, transfer)
            return compute_response_spectrum(np.abs(interpolated), wave)

        axial, lateral, heave = rao.xyz[:, column, :].T
        x, y, z = response(axial), response(lateral), response(heave)
        # The ramp spans pedestal to target. Undo the -pitch * length term
        # from the uncompensated tip before evaluating slope to horizontal.
        pedestal_z = heave + length * rao.sov_pitch_rad_per_m[:, column]
        resultant = x + y + z
        vertical = amplitude(z, 0)
        # Lateral tip offset for slew; linearised ramp inclination.
        checks = (
            ("telescope", amplitude(x, 0), stroke),
            ("slew", amplitude(y, 0), length * sin(radians(gangway.slew_deg))),
            ("heave", vertical, gangway.heave_comp_m),
            (
                "inclination",
                amplitude(response(pedestal_z), 0),
                length * radians(gangway.inclination_deg),
            ),
            ("velocity", amplitude(resultant, 2), gangway.max_velocity_mps),
            ("acceleration", amplitude(resultant, 4), gangway.max_acceleration_mps2),
        )
        for name, demand, capacity in checks:
            if demand > 0 and capacity / demand < best.hs_limit_significant_m:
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
) -> GangwayOperabilityTable:
    """Evaluate scatter upper edges and optionally paired, equally spaced records.

    All supplied headings and criteria must pass. Treat a crossing as a stop
    (including reaching an operational telescope limit, DNV-ST-0358 §6.3.2.2).
    Limits use significant single amplitude (2σ); 13.5% of narrow-band
    cycle amplitudes exceed it. Operability is the occurrence-weighted screen
    against that statistic, not an extreme-excursion probability.
    Both scatter and persistence require Hs strictly below the crossing.
    The scalar analyse_persistence helper instead includes equality.
    Persistence uses actual observation periods, independent of scatter bins.
    """
    validate_citation(DNV_ST_0358)
    hs = finite_grid(scatter_diagram.hs_bins, "Hs bins")
    tp = finite_grid(scatter_diagram.tp_bins, "Tp bins", positive_values=True)
    if np.any(hs < 0) or np.any(np.diff(hs) <= 0) or np.any(np.diff(tp) <= 0):
        raise ValueError(
            "Hs must be nonnegative and both bin grids strictly increasing"
        )

    cache: dict[float, PeriodLimit] = {}

    def limit(period: float) -> PeriodLimit:
        if period not in cache:
            cache[period] = _period_limit(float(period), gangway, relative_rao)
        return cache[period]

    limits = tuple(limit(t) for t in tp)
    operable = hs[:, None] < [p.hs_limit_significant_m for p in limits]
    pct = scatter_diagram.operability_pct(operable)
    persistence = None
    if hs_timeseries is not None or tp_timeseries is not None:
        heights = finite_grid(hs_timeseries, "Hs timeseries")
        periods = finite_grid(tp_timeseries, "Tp timeseries", positive_values=True)
        if len(heights) != len(periods) or np.any(heights < 0):
            raise ValueError("paired Hs/Tp observations required with nonnegative Hs")
        mask = heights < [limit(t).hs_limit_significant_m for t in periods]
        persistence = analyse_window_mask(mask, time_step_hours)
    return GangwayOperabilityTable(hs, limits, operable, pct, persistence, DNV_ST_0358)

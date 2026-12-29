"""General post-processing utilities for OrcaFlex results.

Provides time series statistics extraction (max, min, std, significant),
range graph generation (tension/bending vs arc length), envelope plots,
and extreme value analysis (Gumbel/Weibull fitting).

Does NOT require OrcFxAPI — works on numpy arrays and pandas DataFrames.

References:
    - DNV-RP-C205: Environmental Conditions and Environmental Loads
    - Gumbel (1958): Statistics of Extremes
    - API RP 2SK: Design and Analysis of Stationkeeping Systems (statistics)
"""

import math
from typing import Dict, List, Optional, Tuple, Union

import numpy as np
import pandas as pd
from pydantic import BaseModel, Field
from scipy import stats as sp_stats

from digitalmodel.common.validate import finite_values


# ---------------------------------------------------------------------------
# Time series statistics
# ---------------------------------------------------------------------------

class TimeSeriesStats(BaseModel):
    """Statistical summary of a time series."""
    name: str = Field("", description="Variable name")
    n_samples: int = Field(0, ge=0, description="Number of samples")
    mean: float = Field(0.0, description="Mean value")
    std: float = Field(0.0, ge=0.0, description="Standard deviation")
    min_val: float = Field(0.0, description="Minimum value")
    max_val: float = Field(0.0, description="Maximum value")
    significant: float = Field(0.0, description="Significant value (mean of top 1/3)")
    p01: float = Field(0.0, description="1st percentile")
    p05: float = Field(0.0, description="5th percentile")
    p50: float = Field(0.0, description="50th percentile (median)")
    p95: float = Field(0.0, description="95th percentile")
    p99: float = Field(0.0, description="99th percentile")
    rms: float = Field(0.0, ge=0.0, description="Root mean square")
    skewness: float = Field(0.0, description="Skewness")
    kurtosis: float = Field(0.0, description="Excess kurtosis")


def compute_time_series_stats(
    data: np.ndarray,
    name: str = "",
) -> TimeSeriesStats:
    """Compute comprehensive statistics from a time series.

    Args:
        data: 1D array of time series values.
        name: Variable name for labeling.

    Returns:
        TimeSeriesStats with all statistical measures.
    """
    if len(data) == 0:
        return TimeSeriesStats(name=name)

    data = np.asarray(data, dtype=float)
    n = len(data)

    # Significant value: mean of top 1/3 of absolute values
    sorted_abs = np.sort(np.abs(data))
    n_third = max(1, n // 3)
    significant = float(np.mean(sorted_abs[-n_third:]))

    # RMS
    rms = float(np.sqrt(np.mean(data**2)))

    return TimeSeriesStats(
        name=name,
        n_samples=n,
        mean=round(float(np.mean(data)), 6),
        std=round(float(np.std(data, ddof=1)) if n > 1 else 0.0, 6),
        min_val=round(float(np.min(data)), 6),
        max_val=round(float(np.max(data)), 6),
        significant=round(significant, 6),
        p01=round(float(np.percentile(data, 1)), 6),
        p05=round(float(np.percentile(data, 5)), 6),
        p50=round(float(np.percentile(data, 50)), 6),
        p95=round(float(np.percentile(data, 95)), 6),
        p99=round(float(np.percentile(data, 99)), 6),
        rms=round(rms, 6),
        skewness=round(float(sp_stats.skew(data)), 6) if n > 2 else 0.0,
        kurtosis=round(float(sp_stats.kurtosis(data)), 6) if n > 3 else 0.0,
    )


# ---------------------------------------------------------------------------
# Range graph (arc length profile)
# ---------------------------------------------------------------------------

class RangeGraphData(BaseModel):
    """Range graph data: statistics vs arc length.

    Used for tension/bending moment/curvature envelope plots.
    """
    variable_name: str = Field("", description="Variable plotted")
    arc_lengths: List[float] = Field(default_factory=list, description="Arc length positions (m)")
    mean_values: List[float] = Field(default_factory=list, description="Mean at each position")
    max_values: List[float] = Field(default_factory=list, description="Max at each position")
    min_values: List[float] = Field(default_factory=list, description="Min at each position")
    std_values: List[float] = Field(default_factory=list, description="Std at each position")

    @property
    def max_of_max(self) -> float:
        """Overall maximum across all positions."""
        return max(self.max_values) if self.max_values else 0.0

    @property
    def min_of_min(self) -> float:
        """Overall minimum across all positions."""
        return min(self.min_values) if self.min_values else 0.0


def generate_range_graph(
    arc_lengths: np.ndarray,
    time_histories: np.ndarray,
    variable_name: str = "Effective Tension (kN)",
) -> RangeGraphData:
    """Generate range graph data from time histories at multiple positions.

    Args:
        arc_lengths: Nonempty 1D array of finite real positions in metres.
        time_histories: Finite real readings, one column per position and
            at least one time step. A single position also accepts a 1D series.
        variable_name: Text label for the plotted variable.

    Returns:
        RangeGraphData with statistics at each position.
    """
    positions = finite_values("arc_lengths", arc_lengths)
    histories = finite_values("time_histories", time_histories)
    if histories.ndim == 1:
        histories = histories[:, None]
    if (positions.ndim != 1 or histories.ndim != 2 or not histories.size
            or histories.shape[1] != len(positions)):
        raise ValueError("Expected one nonempty history per arc length")

    return RangeGraphData(
        variable_name=variable_name,
        arc_lengths=positions.tolist(),
        mean_values=histories.mean(axis=0).tolist(),
        max_values=histories.max(axis=0).tolist(),
        min_values=histories.min(axis=0).tolist(),
        std_values=histories.std(axis=0, ddof=int(len(histories) > 1)).tolist(),
    )


# ---------------------------------------------------------------------------
# Extreme value analysis
# ---------------------------------------------------------------------------

def encounter_probability(return_period: float, design_life: float) -> float:
    """Calculate the chance of at least one exceedance over a design life.

    Basis: USACE EM 1110-2-1415, Hydrologic Frequency Analysis,
    5 March 1993 edition, paragraph 3-5, "Risk" (binomial model):
    https://www.publications.usace.army.mil/Portals/76/Publications/EngineerManuals/EM_1110-2-1415.pdf

    Independent years have constant annual exceedance probability ``q = 1 / T``.
    The probability of no exceedance in N years is ``(1 - q) ** N``;
    its complement gives ``p = 1 - (1 - 1 / T) ** N``. For noninteger N,
    the same survival power is an interpolation assumption. Applicability
    of independence and constant annual probability requires a separate
    assessment for a particular design. A return period does not specify
    the time between successive events.

    Args:
        return_period: Finite return period T in years, at least 1.
        design_life: Finite design life N in years, greater than 0.

    Returns:
        Probability of at least one exceedance, between 0 and 1.

    Raises:
        ValueError: If either input is outside its stated range.
    """
    if not math.isfinite(return_period) or return_period < 1:
        raise ValueError("return_period must be finite and at least 1 year")
    if not math.isfinite(design_life) or design_life <= 0:
        raise ValueError("design_life must be finite and greater than 0 years")
    if return_period == 1:
        return 1.0
    return -math.expm1(design_life * math.log1p(-1.0 / return_period))


def return_period_for_probability(probability: float, design_life: float) -> float:
    """Calculate the return period for a target lifetime encounter probability.

    Basis: USACE EM 1110-2-1415, Hydrologic Frequency Analysis,
    5 March 1993 edition, paragraph 3-5, "Risk"; the retrievable reference
    and model assumptions are given in :func:`encounter_probability`.
    Algebraic rearrangement of that model gives ``1 - p = (1 - 1 / T) ** N``,
    then ``(1 - p) ** (1 / N) = 1 - 1 / T``, and hence
    ``T = 1 / (1 - (1 - p) ** (1 / N))``.

    Args:
        probability: Finite target probability, greater than 0 and at most 1.
            Zero is excluded because it requires an infinite return period.
        design_life: Finite design life in years, greater than 0.

    Returns:
        Required return period in years, at least 1. Returns ``math.inf``
        if the required period exceeds the floating-point range.

    Raises:
        ValueError: If either input is outside its stated range.
    """
    if not math.isfinite(probability) or not 0 < probability <= 1:
        raise ValueError("probability must be finite, greater than 0 and at most 1")
    if not math.isfinite(design_life) or design_life <= 0:
        raise ValueError("design_life must be finite and greater than 0 years")
    if probability == 1:
        return 1.0
    annual_probability = -math.expm1(math.log1p(-probability) / design_life)
    return 1.0 / annual_probability if annual_probability > 0 else math.inf


class ExtremeValueResult(BaseModel):
    """Result of extreme value analysis."""
    distribution: str = Field(..., description="Distribution fitted (Gumbel or Weibull)")
    location: float = Field(0.0, description="Location parameter (mu)")
    scale: float = Field(0.0, description="Scale parameter (sigma/beta)")
    shape: float = Field(0.0, description="Shape parameter (for Weibull)")
    return_values: Dict[str, float] = Field(default_factory=dict,
                                             description="Return period -> extreme value")
    ks_statistic: float = Field(0.0, description="Kolmogorov-Smirnov statistic")
    ks_pvalue: float = Field(0.0, description="KS test p-value")


def fit_gumbel(
    maxima: np.ndarray,
    return_periods: Optional[List[float]] = None,
) -> ExtremeValueResult:
    """Fit Gumbel (Type I) extreme value distribution to block maxima.

    CDF: F(x) = exp(-exp(-(x-mu)/sigma))

    Args:
        maxima: Array of block maxima (e.g., 3-hour storm maxima).
        return_periods: Return periods in same units as block duration.

    Returns:
        ExtremeValueResult with fitted parameters and return values.

    Reference: Gumbel (1958), DNV-RP-C205 Section 3.4.
    """
    if return_periods is None:
        return_periods = [10, 50, 100, 1000]

    maxima = np.asarray(maxima, dtype=float)

    # Fit using scipy
    loc, scale = sp_stats.gumbel_r.fit(maxima)

    # Return values: x_T = mu + sigma * (-ln(-ln(1 - 1/T)))
    return_values = {}
    for T in return_periods:
        p = 1.0 - 1.0 / T
        x_T = sp_stats.gumbel_r.ppf(p, loc=loc, scale=scale)
        return_values[f"{T:.0f}"] = round(float(x_T), 4)

    # Goodness-of-fit
    ks_stat, ks_p = sp_stats.kstest(maxima, "gumbel_r", args=(loc, scale))

    return ExtremeValueResult(
        distribution="Gumbel",
        location=round(float(loc), 4),
        scale=round(float(scale), 4),
        shape=0.0,
        return_values=return_values,
        ks_statistic=round(float(ks_stat), 4),
        ks_pvalue=round(float(ks_p), 4),
    )


def fit_weibull(
    maxima: np.ndarray,
    return_periods: Optional[List[float]] = None,
) -> ExtremeValueResult:
    """Fit a 3-parameter Weibull distribution to maxima by maximum likelihood.

    Shape, location and scale are all estimated; the location is not fixed
    at zero. The support is ``x >= location``. At least 10 finite, nonconstant
    maxima are required; 50 or more are recommended because small samples
    often yield a degenerate MLE. Sample count alone does not establish fit
    reliability. Fits with shape < 1 or location within one millionth of the
    sample range of its minimum are rejected before return values are computed.

    Args:
        maxima: Array of extreme values.
        return_periods: Return periods.

    Returns:
        ExtremeValueResult with fitted parameters.

    Raises:
        ValueError: If the input is invalid or the fitted Weibull is degenerate.

    Reference: DNV-RP-C205 Section 3.4.
    """
    if return_periods is None:
        return_periods = [10, 50, 100, 1000]

    maxima = np.asarray(maxima, dtype=float)
    if (
        maxima.ndim != 1 or maxima.size < 10
        or not np.isfinite(maxima).all() or np.ptp(maxima) <= 0
    ):
        raise ValueError("Weibull fitting requires at least 10 finite, nonconstant maxima")

    # Fit Weibull (3-param: shape c, loc, scale)
    shape, loc, scale = sp_stats.weibull_min.fit(maxima)
    location_tolerance = 1e-6 * float(np.ptp(maxima))
    if (
        not np.isfinite([shape, loc, scale]).all() or scale <= 0
        or shape < 1 or float(np.min(maxima)) - loc <= location_tolerance
    ):
        raise ValueError(
            "degenerate Weibull fit: nonfinite parameters, nonpositive scale, "
            "shape < 1 or location at the sample minimum; use more maxima "
            "or a different extreme-value model"
        )

    return_values = {}
    for T in return_periods:
        p = 1.0 - 1.0 / T
        x_T = sp_stats.weibull_min.ppf(p, shape, loc=loc, scale=scale)
        return_values[f"{T:.0f}"] = round(float(x_T), 4)

    ks_stat, ks_p = sp_stats.kstest(maxima, "weibull_min", args=(shape, loc, scale))

    return ExtremeValueResult(
        distribution="Weibull",
        location=round(float(loc), 4),
        scale=round(float(scale), 4),
        shape=round(float(shape), 4),
        return_values=return_values,
        ks_statistic=round(float(ks_stat), 4),
        ks_pvalue=round(float(ks_p), 4),
    )


# ---------------------------------------------------------------------------
# Multi-seed processing
# ---------------------------------------------------------------------------

class MultiSeedSummary(BaseModel):
    """Summary statistics across multiple random seeds.

    Common in OrcaFlex dynamic analysis where multiple seeds are run
    for the same sea state to capture statistical variability.

    Reference: API RP 2SK Section 6.3.
    """
    n_seeds: int = Field(0, description="Number of seeds")
    max_of_max: float = Field(0.0, description="Maximum of all seed maxima")
    mean_of_max: float = Field(0.0, description="Mean of seed maxima")
    std_of_max: float = Field(0.0, description="Std dev of seed maxima")
    mpme: float = Field(0.0, description="Most Probable Maximum Extreme (Gumbel)")
    characteristic: float = Field(0.0, description="Characteristic extreme (mean + 1.28*std)")


def process_multi_seed(
    seed_maxima: np.ndarray,
    variable_name: str = "",
) -> MultiSeedSummary:
    """Process results from multiple random seeds.

    Calculates MPME (Most Probable Maximum Extreme) and characteristic
    extreme values from seed maxima.

    MPME = mean - 0.5772 * std * sqrt(6) / pi  (Gumbel mode)

    Args:
        seed_maxima: Array of maximum values, one per seed.
        variable_name: Name of the variable.

    Returns:
        MultiSeedSummary with combined statistics.

    Reference: API RP 2SK Section 6.3.
    """
    n = len(seed_maxima)
    if n == 0:
        return MultiSeedSummary()

    seed_maxima = np.asarray(seed_maxima, dtype=float)
    mean_max = float(np.mean(seed_maxima))
    std_max = float(np.std(seed_maxima, ddof=1)) if n > 1 else 0.0

    # MPME via Gumbel: mode = mean - 0.5772 * sigma_gumbel
    # sigma_gumbel = std * sqrt(6) / pi
    sigma_gumbel = std_max * math.sqrt(6) / math.pi if n > 1 else 0.0
    euler_mascheroni = 0.5772
    mpme = mean_max - euler_mascheroni * sigma_gumbel  # This is the mode

    # Characteristic: mean + 1.28 * std (90th percentile approx)
    characteristic = mean_max + 1.28 * std_max

    return MultiSeedSummary(
        n_seeds=n,
        max_of_max=float(np.max(seed_maxima)),
        mean_of_max=mean_max,
        std_of_max=std_max,
        mpme=mpme,
        characteristic=characteristic,
    )

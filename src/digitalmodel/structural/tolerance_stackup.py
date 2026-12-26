"""One-dimensional tolerance stack-up: worst case, root sum square, Monte Carlo.

A chain of dimensions, each with its nominal value and its plus and minus
tolerances, is combined into the gap it controls. Three methods are reported
from the same chain, because they answer different questions:

* worst case: the gap limits when every dimension sits at its extreme
  simultaneously. It bounds the assembly but is reached only in that corner.
* root sum square (RSS): the statistical combination of the equal-bilateral
  half-widths, sqrt(sum(h_i^2)), with every tolerance treated as the same
  multiple of its standard deviation. It is not a bound.
* Monte Carlo: the gap distribution sampled from the stated per-dimension
  distribution, with percentiles, the fraction outside the specification
  limits and the capability indices of the sample.

Units are the caller's own and must be consistent across the chain; nothing
here assumes mm or inches. ``sense`` is +1 for a dimension that adds to the
gap and -1 for one that is removed from it. An asymmetric tolerance is
converted to an equal-bilateral pair about its own mid-point for RSS and
Monte Carlo, and the mean gap carries the resulting shift; the worst-case
limits keep the asymmetry as given.

Home: the structural domain, as a dimensional screen of a mechanical part
chain; it reads no geometry and no CAD file.

Scope. This is a dimensional screen, not a GD&T analysis: it carries no
datum structure, no bonus tolerance from a maximum-material condition, no
form, orientation or position control and no assembly-sequence effect, so a
chain derived from a drawing must be built by the engineer who reads the
datums. Geometric concepts of ASME Y14.5 are referenced by name only; no
standard text, table or value is reproduced or supplied here.

Sources, locators only:

* Process capability Cp and Cpk, NIST/SEMATECH e-Handbook of Statistical
  Methods, section 6.1.6, https://doi.org/10.18434/M32189
* Worst-case and root-sum-square combination of independent tolerances, and
  the variance of a uniform band (half-width^2/3), standard propagation of
  variance for a sum of independent variables (JCGM 100:2008, 5.1.2 and
  4.3.7), https://www.bipm.org/en/committees/jc/jcgm/publications
* Geometric dimensioning and tolerancing vocabulary: ASME Y14.5, by name.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Mapping, Optional, Sequence

import numpy as np

__all__ = [
    "Dimension",
    "Contribution",
    "Capability",
    "MonteCarloResult",
    "StackupResult",
    "METHODS",
    "DISTRIBUTIONS",
    "capability_indices",
    "rss_tolerance",
    "worst_case_limits",
    "tolerance_stackup_1d",
]

METHODS = ("worst_case", "rss", "monte_carlo")
DISTRIBUTIONS = ("normal", "uniform")
MAX_SAMPLES = 10_000_000
_PERCENTILES = (0.135, 2.5, 50.0, 97.5, 99.865)

SCREENING_NOTICE = (
    "Dimensional screen only: no datum structure, bonus tolerance, form, "
    "orientation or position control and no assembly sequence is modelled. "
    "ASME Y14.5 concepts are referenced by name; the chain and its datums are "
    "the engineer's input."
)


@dataclass(frozen=True)
class Dimension:
    """One link of the chain, in the caller's own consistent length unit."""

    name: str
    nominal: float
    plus_tolerance: float
    minus_tolerance: float
    sense: int = 1
    distribution: str = "normal"
    sigma_factor: float = 3.0


@dataclass(frozen=True)
class Contribution:
    name: str
    half_width: float
    variance_share: float


@dataclass(frozen=True)
class Capability:
    cp: float
    cpk: float
    sigma: float
    mean: float
    basis: str


@dataclass(frozen=True)
class MonteCarloResult:
    samples: int
    seed: Optional[int]
    mean: float
    standard_deviation: float
    minimum: float
    maximum: float
    percentiles: Mapping[str, float]
    fraction_out_of_specification: Optional[float]
    percent_out_of_specification: Optional[float]


@dataclass(frozen=True)
class StackupResult:
    method: str
    nominal_gap: float
    mean_gap: float
    worst_case_min: float
    worst_case_max: float
    rss_tolerance: float
    rss_min: float
    rss_max: float
    contributions: tuple[Contribution, ...]
    governing_contribution: Contribution
    monte_carlo: Optional[MonteCarloResult]
    capability: Optional[Capability]
    notes: tuple[str, ...]
    sources: tuple[str, ...]
    review_block: tuple[str, ...]


def _real(name: str, value: object) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float, np.integer, np.floating)):
        raise ValueError(f"{name} must be a finite real number")
    number = float(value)
    if not math.isfinite(number):
        raise ValueError(f"{name} must be a finite real number")
    return number


def _check_chain(dimension_chain: Sequence[Dimension]) -> tuple[Dimension, ...]:
    chain = tuple(dimension_chain)
    if not chain:
        raise ValueError("dimension_chain must contain at least one dimension")
    total_tolerance = 0.0
    for index, d in enumerate(chain):
        label = d.name if isinstance(d.name, str) and d.name else f"dimension[{index}]"
        _real(f"{label} nominal", d.nominal)
        plus = _real(f"{label} plus_tolerance", d.plus_tolerance)
        minus = _real(f"{label} minus_tolerance", d.minus_tolerance)
        if plus < 0 or minus < 0:
            raise ValueError(f"{label}: plus_tolerance and minus_tolerance are magnitudes >= 0")
        if d.sense not in (1, -1):
            raise ValueError(f"{label}: sense must be +1 (adds to the gap) or -1 (removed)")
        if d.distribution not in DISTRIBUTIONS:
            raise ValueError(
                f"{label}: distribution must be one of {DISTRIBUTIONS}, got {d.distribution!r}"
            )
        factor = _real(f"{label} sigma_factor", d.sigma_factor)
        if factor <= 0:
            raise ValueError(f"{label}: sigma_factor must be positive")
        total_tolerance += plus + minus
    if total_tolerance == 0:
        raise ValueError("every tolerance in the chain is zero: nothing to stack")
    return chain


def worst_case_limits(dimension_chain: Sequence[Dimension]) -> tuple[float, float, float]:
    """Return (minimum gap, maximum gap, nominal gap) at the extreme corner.

    A dimension that adds to the gap contributes its plus tolerance to the
    maximum and its minus tolerance to the minimum; a removed dimension
    contributes the other way round.
    """
    chain = _check_chain(dimension_chain)
    nominal = sum(d.sense * float(d.nominal) for d in chain)
    up = sum(
        float(d.plus_tolerance) if d.sense > 0 else float(d.minus_tolerance) for d in chain
    )
    down = sum(
        float(d.minus_tolerance) if d.sense > 0 else float(d.plus_tolerance) for d in chain
    )
    return nominal - down, nominal + up, nominal


def _bilateral(d: Dimension) -> tuple[float, float]:
    """Equal-bilateral (mean shift, half-width) of one dimension."""
    plus, minus = float(d.plus_tolerance), float(d.minus_tolerance)
    return (plus - minus) / 2.0, (plus + minus) / 2.0


def rss_tolerance(dimension_chain: Sequence[Dimension]) -> float:
    """sqrt(sum(h_i^2)) over the equal-bilateral half-widths of the chain.

    Independent dimensions, each tolerance the same multiple of its standard
    deviation. The sense does not enter: a removed dimension contributes its
    variance like any other.
    """
    chain = _check_chain(dimension_chain)
    return math.sqrt(sum(_bilateral(d)[1] ** 2 for d in chain))


def capability_indices(
    *,
    mean: float,
    sigma: float,
    lower_spec_limit: float,
    upper_spec_limit: float,
    basis: str = "caller-supplied sigma",
) -> Capability:
    """Cp = (USL - LSL)/(6 sigma); Cpk = min(USL - mean, mean - LSL)/(3 sigma).

    NIST/SEMATECH e-Handbook 6.1.6. Cpk below Cp is the penalty for a mean
    away from the middle of the specification band; neither index implies a
    yield without the distribution assumption behind it.
    """
    mean = _real("mean", mean)
    sigma = _real("sigma", sigma)
    lower = _real("lower_spec_limit", lower_spec_limit)
    upper = _real("upper_spec_limit", upper_spec_limit)
    if sigma <= 0:
        raise ValueError("sigma must be positive")
    if not upper > lower:
        raise ValueError("upper_spec_limit must exceed lower_spec_limit")
    cp = (upper - lower) / (6 * sigma)
    cpk = min(upper - mean, mean - lower) / (3 * sigma)
    return Capability(cp=cp, cpk=cpk, sigma=sigma, mean=mean, basis=basis)


def _sample(chain: tuple[Dimension, ...], samples: int, seed: Optional[int]) -> np.ndarray:
    rng = np.random.default_rng(seed)
    total = np.zeros(samples, dtype=float)
    for d in chain:
        shift, half = _bilateral(d)
        centre = float(d.nominal) + shift
        if half == 0:
            draw = np.full(samples, centre)
        elif d.distribution == "normal":
            draw = rng.normal(centre, half / float(d.sigma_factor), samples)
        else:
            draw = rng.uniform(centre - half, centre + half, samples)
        total += d.sense * draw
    return total


def tolerance_stackup_1d(
    dimension_chain: Sequence[Dimension],
    method: str = "worst_case",
    samples: int = 100_000,
    *,
    seed: Optional[int] = None,
    lower_spec_limit: Optional[float] = None,
    upper_spec_limit: Optional[float] = None,
) -> StackupResult:
    """Stack one chain and report the gap by the requested method.

    Worst-case and RSS limits are reported whatever the method, so the three
    answers can be read side by side. ``monte_carlo`` additionally samples the
    chain; with both specification limits it returns the fraction outside them
    and the capability indices of the sample. A seed makes the sample
    reproducible; without one the draw differs between calls.
    """
    if method not in METHODS:
        raise ValueError(f"method must be one of {METHODS}, got {method!r}")
    chain = _check_chain(dimension_chain)

    low, high, nominal = worst_case_limits(chain)
    rss = rss_tolerance(chain)
    mean_gap = nominal + sum(d.sense * _bilateral(d)[0] for d in chain)

    variance = sum(_bilateral(d)[1] ** 2 for d in chain)
    contributions = tuple(
        Contribution(
            name=d.name,
            half_width=_bilateral(d)[1],
            variance_share=_bilateral(d)[1] ** 2 / variance,
        )
        for d in chain
    )
    governing = max(contributions, key=lambda c: c.variance_share)

    if lower_spec_limit is not None or upper_spec_limit is not None:
        if lower_spec_limit is None or upper_spec_limit is None:
            raise ValueError("supply both spec limits or neither")
        if not _real("upper_spec_limit", upper_spec_limit) > _real(
            "lower_spec_limit", lower_spec_limit
        ):
            raise ValueError("upper_spec_limit must exceed lower_spec_limit")

    notes = [SCREENING_NOTICE]
    monte_carlo: Optional[MonteCarloResult] = None
    capability: Optional[Capability] = None

    if method == "monte_carlo":
        if not isinstance(samples, int) or isinstance(samples, bool):
            raise ValueError("samples must be an integer")
        if samples < 1 or samples > MAX_SAMPLES:
            raise ValueError(f"samples must be between 1 and {MAX_SAMPLES}")
        draw = _sample(chain, samples, seed)
        sigma = float(np.std(draw, ddof=1)) if samples > 1 else 0.0
        fraction: Optional[float] = None
        if lower_spec_limit is not None:
            outside = np.count_nonzero(
                (draw < lower_spec_limit) | (draw > upper_spec_limit)
            )
            fraction = float(outside) / samples
        monte_carlo = MonteCarloResult(
            samples=samples,
            seed=seed,
            mean=float(np.mean(draw)),
            standard_deviation=sigma,
            minimum=float(np.min(draw)),
            maximum=float(np.max(draw)),
            percentiles={
                f"{p}": float(np.percentile(draw, p)) for p in _PERCENTILES
            },
            fraction_out_of_specification=fraction,
            percent_out_of_specification=None if fraction is None else 100 * fraction,
        )
        if lower_spec_limit is not None and sigma > 0:
            capability = capability_indices(
                mean=monte_carlo.mean,
                sigma=sigma,
                lower_spec_limit=lower_spec_limit,
                upper_spec_limit=upper_spec_limit,
                basis=f"Monte Carlo sample standard deviation, {samples} samples",
            )
        notes.append(
            "Monte Carlo draws each dimension independently; a correlated "
            "process (one machine, one setup, one batch) is not modelled."
        )
    elif method == "rss" and lower_spec_limit is not None and rss > 0:
        capability = capability_indices(
            mean=mean_gap,
            sigma=rss / 3.0,
            lower_spec_limit=lower_spec_limit,
            upper_spec_limit=upper_spec_limit,
            basis="RSS half-width treated as 3 sigma (assumption, stated)",
        )

    if method == "worst_case":
        notes.append(
            "Worst case bounds the gap; it is reached only when every "
            "dimension sits at its extreme at once."
        )
    if method == "rss":
        notes.append(
            "RSS is not a bound: the gap can reach the worst-case limits "
            f"{low:.6g} to {high:.6g} in the same chain."
        )

    return StackupResult(
        method=method,
        nominal_gap=nominal,
        mean_gap=mean_gap,
        worst_case_min=low,
        worst_case_max=high,
        rss_tolerance=rss,
        rss_min=mean_gap - rss,
        rss_max=mean_gap + rss,
        contributions=contributions,
        governing_contribution=governing,
        monte_carlo=monte_carlo,
        capability=capability,
        notes=tuple(notes),
        sources=(
            "Cp and Cpk: NIST/SEMATECH e-Handbook of Statistical Methods 6.1.6, "
            "https://doi.org/10.18434/M32189",
            "Propagation of variance for a sum of independent variables and the "
            "uniform-band variance: JCGM 100:2008 (GUM) 4.3.7 and 5.1.2, "
            "https://www.bipm.org/en/committees/jc/jcgm/publications",
            "Geometric dimensioning and tolerancing vocabulary: ASME Y14.5, by name only.",
        ),
        review_block=(),
    )

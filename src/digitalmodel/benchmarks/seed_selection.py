"""Seed selection for irregular-wave runs: golden seed and 3/5-seed subsets (#3829).

Given the maximum of each of N seeds of one sea state, the reference extreme is
the N-seed most probable maximum (MPM) from the Gumbel maximum-likelihood fit in
:mod:`digitalmodel.drilling_riser.postprocess.extremes`. The selection then picks:

* the golden seed: the single seed whose maximum is closest to the N-seed MPM;
* for each subset size k (default 3 and 5): the k-seed subset whose own Gumbel
  MPM is closest to the N-seed MPM (exhaustive search over all C(N, k) subsets).

Each choice reports its estimate, its error against the N-seed MPM and the error
as a percentage. The choice is made in hindsight from all N runs; it is meant
for re-running sensitivity cases of the same sea state with fewer seeds, and its
error on another case is not established. If per-seed time-domain statistics are
given, :func:`~digitalmodel.benchmarks.metrics.check_seed_equivalence` is run on
them and reported alongside.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from itertools import combinations
from typing import Iterable, List, Mapping, Optional, Sequence

import numpy as np

from digitalmodel.drilling_riser.postprocess.extremes import gumbel_fit, gumbel_mpm

from .metrics import SeedEquivalenceResult, TimeDomainStats, check_seed_equivalence


@dataclass(frozen=True)
class SeedChoice:
    """One selected seed set and its error against the N-seed MPM."""

    label: str
    seeds: tuple
    estimate: float
    estimator: str
    error: float
    error_pct: float


@dataclass
class SeedSelection:
    """Result of :func:`select_seeds`."""

    n_seeds: int
    n_seed_mpm: float
    ci_low: float
    ci_high: float
    choices: List[SeedChoice]
    equivalence: Optional[SeedEquivalenceResult] = None
    seed_maxima: dict = field(default_factory=dict)

    def table(self, unit: str = "") -> str:
        """Error table as Markdown (caption below the table)."""
        u = f" [{unit}]" if unit else ""
        lines = [f"| Choice | Seeds | Estimate{u} | Error{u} | Error [%] |",
                 "|---|---|---|---|---|",
                 f"| N-seed MPM | all {self.n_seeds} | {self.n_seed_mpm:.4f} | 0 | 0 |"]
        for c in self.choices:
            seeds = ", ".join(str(s) for s in c.seeds)
            lines.append(f"| {c.label} | {seeds} | {c.estimate:.4f} | {c.error:+.4f} | {c.error_pct:+.2f} |")
        caption = (f"Seed selection against the {self.n_seeds}-seed Gumbel MPM "
                   f"(90 % CI {self.ci_low:.4f}-{self.ci_high:.4f}).")
        if self.equivalence is not None:
            caption += (f" Seed equivalence: CoV max {self.equivalence.cov_max:.3f}, "
                        f"converged = {self.equivalence.converged}.")
        return "\n".join(lines) + "\n\n" + caption


def select_seeds(
    seed_maxima: Mapping[int, float],
    *,
    subset_sizes: Sequence[int] = (3, 5),
    stats_list: Optional[List[TimeDomainStats]] = None,
    model_name: str = "seed selection",
    max_combinations: int = 200_000,
) -> SeedSelection:
    """Pick a golden seed and k-seed subsets closest to the N-seed Gumbel MPM.

    Parameters
    ----------
    seed_maxima: seed id -> maximum of that seed's run.
    subset_sizes: subset sizes k; each must satisfy 2 <= k < N.
    stats_list: optional per-seed statistics for ``check_seed_equivalence``.
    max_combinations: cap on C(N, k) for the exhaustive subset search.
    """
    if any(isinstance(v, (bool, np.bool_)) for v in seed_maxima.values()):
        raise ValueError("seed maxima cannot be booleans")
    if stats_list is not None and {s.seed for s in stats_list} != set(seed_maxima):
        raise ValueError("statistics must cover exactly the fitted seeds")
    seeds = sorted(seed_maxima)
    values = [float(seed_maxima[s]) for s in seeds]
    n = len(values)
    if n < 3:
        raise ValueError("seed selection needs at least 3 seeds")
    if not all(math.isfinite(v) for v in values):
        raise ValueError("seed maxima must be finite")
    fit = gumbel_fit(values)
    ref = fit.mpm
    by_seed = dict(zip(seeds, values))

    def choice(label, chosen, estimate, estimator):
        err = estimate - ref
        pct = 100.0 * err / ref if ref else (0.0 if err == 0 else math.inf)
        return SeedChoice(label, tuple(chosen), float(estimate), estimator, float(err), float(pct))

    golden = min(seeds, key=lambda s: abs(by_seed[s] - ref))
    choices = [choice("golden seed", (golden,), by_seed[golden], "seed maximum")]
    for k in subset_sizes:
        k = int(k)
        if not 2 <= k < n:
            raise ValueError(f"subset size {k} must be at least 2 and below the {n} seeds")
        if math.comb(n, k) > max_combinations:
            raise ValueError(f"C({n}, {k}) = {math.comb(n, k)} subsets exceeds max_combinations")
        best, best_est = None, None
        for subset in combinations(seeds, k):
            est = gumbel_mpm([by_seed[s] for s in subset])
            if best is None or abs(est - ref) < abs(best_est - ref):
                best, best_est = subset, est
        choices.append(choice(f"{k}-seed subset", best, best_est, "Gumbel MPM of subset"))

    equivalence = check_seed_equivalence(model_name, stats_list) if stats_list else None
    return SeedSelection(n_seeds=n, n_seed_mpm=ref, ci_low=fit.ci_low, ci_high=fit.ci_high,
                         choices=choices, equivalence=equivalence, seed_maxima=by_seed)


def linear_seed_signals(
    frequencies: np.ndarray,
    response_spectrum: np.ndarray,
    *,
    seeds: Iterable[int],
    duration_s: float = 10800.0,
    dt_s: float = 0.5,
) -> dict:
    """Linear random-phase time series of a response spectrum, one per seed.

    x(t) = sum_j sqrt(2 S(w_j) dw_j) cos(w_j t + phi_j), phi_j uniform on
    [0, 2 pi) from ``numpy.random.default_rng(seed)``. Synthetic irregular
    runs for testing seed selection; not a substitute for a dynamic analysis.
    When all frequencies are integer multiples of the grid spacing dw,
    the signal repeats after 2 pi / dw (about 628 s for dw = 0.01 rad/s).
    A half-step offset reverses the sign after that interval.
    """
    omega = np.asarray(frequencies, dtype=float)
    s = np.asarray(response_spectrum, dtype=float)
    if omega.ndim != 1 or omega.shape != s.shape or omega.size < 2:
        raise ValueError("frequencies and response_spectrum must be matching 1-D arrays")
    if np.any(np.diff(omega) <= 0) or np.any(s < 0) or not np.all(np.isfinite(s)):
        raise ValueError("frequencies must increase and the spectrum must be finite and >= 0")
    if not (duration_s > 0 and dt_s > 0):
        raise ValueError("duration_s and dt_s must be positive")
    dw = np.gradient(omega)
    amp = np.sqrt(2.0 * s * dw)
    t = np.arange(0.0, duration_s, dt_s)
    out = {}
    for seed in seeds:
        phase = np.random.default_rng(int(seed)).uniform(0.0, 2.0 * np.pi, omega.size)
        out[int(seed)] = amp @ np.cos(np.outer(omega, t) + phase[:, None])
    return out

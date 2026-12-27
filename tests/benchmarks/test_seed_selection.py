"""Golden-seed and 3/5-seed subset selection against the N-seed Gumbel MPM (#3829)."""
from __future__ import annotations

import math
from itertools import combinations

import numpy as np
import pytest

from digitalmodel.benchmarks.metrics import compute_time_domain_stats
from digitalmodel.benchmarks.seed_selection import (
    linear_seed_signals,
    select_seeds,
)
from digitalmodel.drilling_riser.postprocess.extremes import gumbel_fit, gumbel_mpm

# Ten synthetic seed maxima [m] (no project data).
MAXIMA = {1: 2.10, 2: 2.45, 3: 2.02, 4: 2.88, 5: 2.31, 6: 2.20, 7: 2.62, 8: 2.15, 9: 2.39, 10: 2.27}


def test_n_seed_mpm_is_the_gumbel_location_and_near_method_of_moments():
    """Hand cross-check with the Gumbel method of moments.

    mean = 23.39 / 10 = 2.339 m; sample sd (n-1) = 0.2595 m
    scale = sd * sqrt(6) / pi = 0.2595 * 0.7797 = 0.2023 m
    loc = mean - 0.5772 * scale = 2.339 - 0.1168 = 2.222 m
    The maximum-likelihood MPM (``gumbel_fit``) differs from this moment
    estimate by a few per cent only; 3 % is the check here.
    """
    sel = select_seeds(MAXIMA)
    assert sel.n_seed_mpm == pytest.approx(gumbel_fit(list(MAXIMA.values())).mpm, rel=1e-12)
    vals = np.array(list(MAXIMA.values()))
    mom = vals.mean() - 0.5772156649 * vals.std(ddof=1) * math.sqrt(6) / math.pi
    assert mom == pytest.approx(2.222, abs=1e-3)
    assert sel.n_seed_mpm == pytest.approx(mom, rel=0.03)


def test_golden_seed_is_the_seed_maximum_closest_to_the_mpm():
    sel = select_seeds(MAXIMA)
    golden = sel.choices[0]
    assert golden.label == "golden seed"
    expected = min(MAXIMA, key=lambda s: abs(MAXIMA[s] - sel.n_seed_mpm))
    assert golden.seeds == (expected,)
    assert golden.estimate == MAXIMA[expected]
    assert golden.error == pytest.approx(MAXIMA[expected] - sel.n_seed_mpm)
    assert golden.error_pct == pytest.approx(100 * golden.error / sel.n_seed_mpm)


@pytest.mark.parametrize("k", [3, 5])
def test_subset_is_exhaustive_best_by_subset_gumbel_mpm(k):
    sel = select_seeds(MAXIMA)
    choice = next(c for c in sel.choices if len(c.seeds) == k)
    best = min(combinations(sorted(MAXIMA), k),
               key=lambda c: abs(gumbel_mpm([MAXIMA[s] for s in c]) - sel.n_seed_mpm))
    assert choice.seeds == best
    assert choice.estimate == pytest.approx(gumbel_fit([MAXIMA[s] for s in best]).mpm, rel=1e-12)


def test_equal_maxima_give_zero_error():
    """All seeds equal 1.5 m: Gumbel scale 0, MPM 1.5 m, every choice has 0 % error."""
    sel = select_seeds({s: 1.5 for s in range(1, 7)})
    assert sel.n_seed_mpm == pytest.approx(1.5)
    assert all(c.error_pct == pytest.approx(0.0) for c in sel.choices)


def test_table_and_validation():
    sel = select_seeds(MAXIMA)
    text = sel.table()
    assert "golden seed" in text and "5-seed subset" in text and "N-seed MPM" in text
    with pytest.raises(ValueError):
        select_seeds({1: 1.0, 2: 1.1, 3: 1.2}, subset_sizes=(3,))  # subset not smaller than N
    with pytest.raises(ValueError):
        select_seeds({1: 1.0, 2: float("nan"), 3: 1.2, 4: 1.0})
    with pytest.raises(ValueError):
        select_seeds({s: 1.0 + 0.01 * s for s in range(40)}, max_combinations=1000)


def test_seed_equivalence_is_reported_from_time_series_stats():
    """Ten seeds of a linear random-phase response (synthetic box spectrum).

    Each seed's maximum is the sample for the Gumbel fit; check_seed_equivalence
    runs on the same seeds. sigma = sqrt(m0) = sqrt(0.05) = 0.2236 m; for a
    1-hour record and Tz about 10.4 s (N about 345) the Rayleigh MPM is
    0.2236 * sqrt(2 ln 345) = 0.765 m, so the seed maxima lie near that value.
    """
    omega = np.linspace(0.5, 0.7, 201)
    s_resp = 0.25 * np.ones_like(omega)
    signals = linear_seed_signals(omega, s_resp, seeds=range(1, 11), duration_s=3600.0, dt_s=0.5)
    stats = [compute_time_domain_stats(sig, seed) for seed, sig in signals.items()]
    sel = select_seeds({s.seed: s.maximum for s in stats}, stats_list=stats, model_name="synthetic")
    assert sel.equivalence is not None and sel.equivalence.n_seeds == 10
    assert np.std(signals[1]) == pytest.approx(math.sqrt(0.05), rel=0.1)
    assert sel.n_seed_mpm == pytest.approx(0.765, rel=0.15)


def test_equivalence_needs_distinct_and_complete_seeds():
    from digitalmodel.benchmarks.metrics import check_seed_equivalence

    maxima = {1: 1, 2: 1, 3: 2}
    stats = [compute_time_domain_stats(np.array([-x, x]), i) for i, x in maxima.items()]
    assert check_seed_equivalence("m", stats).cov_max == pytest.approx(math.sqrt(1/3) / (4/3))
    with pytest.raises(ValueError):
        check_seed_equivalence("m", [stats[0], stats[0]])
    with pytest.raises(ValueError):
        select_seeds(maxima, subset_sizes=(2,), stats_list=stats[:2])


def test_boolean_seed_maximum():
    with pytest.raises(ValueError):
        select_seeds({1: 100, 2: 110, 3: True}, subset_sizes=(2,))


def test_offset_grid_changes_sign_after_one_spacing_period():
    period = 2 * math.pi / .01
    samples = linear_seed_signals([.505, .515], [1, 1], seeds=[7],
                                  duration_s=2.001 * period, dt_s=period / 1000)[7]
    assert samples[[0, 1000, 2000]] == pytest.approx([.01299961, -.01299961, .01299961])
    assert "integer multiples" in linear_seed_signals.__doc__

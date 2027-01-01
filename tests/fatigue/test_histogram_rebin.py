"""Golden cases for fatigue histogram re-binning (issue #7830).

The golden values come from the issue: the legacy workbook's formulas evaluated
with synthetic inputs, cases 3 and 4 corrected as the issue states. S-N curve:
DNV-RP-C203 curve D in seawater with cathodic protection (log a1 11.764,
m1 3, log a2 15.606, m2 5); edition and table number unconfirmed in the issue.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.fatigue.histogram_rebin import (
    cumulative_fraction,
    edges_for_counts,
    fit_representative_factor,
    histogram_damage,
    rebin_to_edges,
)

CURVE_D_CP = (11.764, 3.0, 15.606, 5.0)
EDGES = [float(10 * i) for i in range(12)]  # 0, 10, ..., 110 MPa
COUNTS = [4.0e6, 2.5e6, 1.5e6, 9.0e5, 5.0e5, 3.0e5, 1.5e5, 8.0e4, 4.0e4, 2.0e4, 0.0]
N_TOT = 9.99e6
D0 = 0.2380499856


def _close(actual, expected, rel):
    assert len(actual) == len(expected)
    for a, e in zip(actual, expected):
        assert a == pytest.approx(e, rel=rel, abs=1e-9)


def _rebinned_k(new_edges, new_counts):
    return fit_representative_factor(new_edges, new_counts, D0, CURVE_D_CP)


def test_original_damage_at_half_bin():
    damage = histogram_damage(EDGES, COUNTS, 0.5, CURVE_D_CP)
    assert damage == pytest.approx(D0, rel=1e-8)


def test_cumulative_fraction_ends():
    assert cumulative_fraction(0.0, EDGES, COUNTS) == 0.0
    assert cumulative_fraction(110.0, EDGES, COUNTS) == 1.0
    assert cumulative_fraction(150.0, EDGES, COUNTS) == 1.0
    assert cumulative_fraction(15.0, EDGES, COUNTS) == pytest.approx(5.25e6 / N_TOT, rel=1e-12)


def test_case1_rebin_to_edges_top_above_support():
    new_edges = [0, 15, 30, 45, 60, 75, 90, 120]
    edges, counts = rebin_to_edges(EDGES, COUNTS, new_edges)
    assert edges == [float(e) for e in new_edges]
    _close(counts, [5.25e6, 2.75e6, 1.15e6, 5.5e5, 1.9e5, 8.0e4, 2.0e4], 1e-9)
    assert sum(counts) == pytest.approx(N_TOT, rel=1e-12)
    k = _rebinned_k(edges, counts)
    assert k == pytest.approx(0.422781, abs=1e-6)
    assert edges[0] + k * (edges[1] - edges[0]) == pytest.approx(6.341720, abs=1.5e-5)
    assert edges[1] + k * (edges[2] - edges[1]) == pytest.approx(21.341720, abs=1.5e-5)
    assert edges[-2] + k * (edges[-1] - edges[-2]) == pytest.approx(102.683440, abs=3e-5)


def test_case2_rebin_adds_closing_bin():
    edges, counts = rebin_to_edges(EDGES, COUNTS, [0, 5, 12.5, 25, 37.5, 50])
    assert edges == [0.0, 5.0, 12.5, 25.0, 37.5, 50.0, 110.0]
    _close(counts, [2.0e6, 2.625e6, 2.625e6, 1.425e6, 7.25e5, 5.9e5], 1e-9)
    assert sum(counts) == pytest.approx(N_TOT, rel=1e-12)
    assert _rebinned_k(edges, counts) == pytest.approx(0.296329, abs=1e-6)


def test_case3_top_edge_equal_to_original_top_is_corrected():
    edges, counts = rebin_to_edges(EDGES, COUNTS, [0, 25, 50, 75, 110])
    assert edges == [0.0, 25.0, 50.0, 75.0, 110.0]
    _close(counts, [7.25e6, 2.15e6, 4.9e5, 1.0e5], 1e-9)
    assert min(counts) > 0.0  # the workbook returns -9 890 000 for the last bin
    k = _rebinned_k(edges, counts)
    assert k == pytest.approx(0.386529, abs=1e-6)
    # the issue's representative values use k rounded to 1e-6: tolerance width * 1e-6
    reps = [lo + k * (hi - lo) for lo, hi in zip(edges[:-1], edges[1:])]
    for rep, expected in zip(reps, [9.663225, 34.663225, 59.663225, 88.528515]):
        assert rep == pytest.approx(expected, abs=3.5e-5)


def test_case4_edges_for_counts_sums_every_bin():
    new_counts = [5.0e6, 3.0e6, 1.5e6, 4.0e5, 6.0e4]
    edges = edges_for_counts(EDGES, COUNTS, new_counts)
    _close(edges, [0.0, 14.06024096, 30.26773762, 54.28714859, 79.97740964, 100.0], 1e-9)
    k = _rebinned_k(edges, new_counts)
    assert k == pytest.approx(0.440112, abs=1e-6)  # workbook 0.440132 drops bin 1


def test_case5_fit_k_to_target_damage():
    k = fit_representative_factor(EDGES, COUNTS, 0.2, CURVE_D_CP)
    assert k == pytest.approx(0.266130, abs=1e-6)
    assert EDGES[0] + k * 10 == pytest.approx(2.661304, abs=1e-5)
    assert EDGES[1] + k * 10 == pytest.approx(12.661304, abs=1e-5)


@pytest.mark.parametrize("target", [1e-6, 10.0])
def test_target_outside_k_range_raises(target):
    with pytest.raises(ValueError, match="target_damage"):
        fit_representative_factor(EDGES, COUNTS, target, CURVE_D_CP)


def test_factors_scale_damage():
    base = histogram_damage(EDGES, COUNTS, 0.5, CURVE_D_CP)
    assert histogram_damage(EDGES, COUNTS, 0.5, CURVE_D_CP, damage_factor=3.0) == pytest.approx(
        3.0 * base, rel=1e-12
    )
    single = histogram_damage(EDGES, COUNTS, 0.5, (11.764, 3.0))
    expected = sum(
        n / 10 ** (11.764 - 3.0 * math.log10(lo + 5.0)) for lo, n in zip(EDGES[:-1], COUNTS)
    )
    assert single == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize(
    "edges, counts",
    [
        ([0.0, 10.0], [1.0, 2.0]),  # length mismatch
        ([0.0, 10.0, 5.0], [1.0, 2.0]),  # not ascending
        ([0.0, 10.0, 20.0], [1.0, -2.0]),  # negative count
        ([0.0, 10.0, 20.0], [0.0, 0.0]),  # no cycles
        ([0.0, float("nan"), 20.0], [1.0, 2.0]),
    ],
)
def test_invalid_histogram_raises(edges, counts):
    with pytest.raises(ValueError):
        rebin_to_edges(edges, counts, [0.0, 20.0])


def test_new_edges_must_start_at_original_lower_edge():
    with pytest.raises(ValueError, match="new_edges"):
        rebin_to_edges(EDGES, COUNTS, [5.0, 20.0])


def test_k_outside_unit_interval_raises():
    with pytest.raises(ValueError, match="k"):
        histogram_damage(EDGES, COUNTS, 1.5, CURVE_D_CP)


def test_fractional_counts_keep_left_edge_of_empty_interval():
    n = 100002.2
    counts = [n, n]
    for requested in ([1, 1], counts):
        edges = edges_for_counts([0, 10, 90, 100], [n, 0, n], requested)
        assert edges == [0, 10, 100]
        # Curve D at 5 and 55 MPa, both below the knee.
        expected = n * (5**5 + 55**5) / 10**15.606
        assert histogram_damage(edges, counts, 0.5, CURVE_D_CP) == pytest.approx(expected)


@pytest.mark.parametrize("counts", [[0, 1, 1], [1, 0, 1], [1, 1, 0]])
def test_zero_count_uses_empty_interval(counts):
    edges = [0, 10, 20, 30]
    assert edges_for_counts(edges, counts, counts) == edges
    with pytest.raises(ValueError, match="new_counts"):
        edges_for_counts(edges, [1, 1, 1], counts)


def test_consecutive_zero_counts_share_the_empty_interval():
    assert edges_for_counts([0, 10, 90, 100], [1, 0, 1], [1, 0, 0, 1]) == [0, 10, 50, 90, 100]


def test_negative_stress_is_invalid_only_for_damage():
    assert cumulative_fraction(-50, [-100, 0], [1e6]) == 0.5
    with pytest.raises(ValueError, match="stress"):
        histogram_damage([-100, 0], [1e6], 0.5, CURVE_D_CP)


def test_zero_damage_endpoint():
    assert fit_representative_factor([0, 100], [1e6], 0, CURVE_D_CP) == 0
    with pytest.raises(ValueError, match="outside"):
        fit_representative_factor([10, 100], [1e6], 0, CURVE_D_CP)


# Review round 2: 20 requested bins on [0, 10, 90, 100] with 9002.7 and 11003.3
# cycles. Nine bins hold 9 / 20 = 0.45 of the requested total, exactly the
# fraction below the empty 10-90 MPa bin (9002.7 / 20006 = 0.45), so the ninth
# edge is 10 MPa at every scale. Edges: 10 i / 9 up to 10, then 90 + 10 i / 11.
SPLIT_EDGES = [0, 10, 90, 100]
SPLIT_COUNTS = [9002.7, 0, 11003.3]
SPLIT_EXPECTED = [10 * i / 9 for i in range(10)] + [90 + 10 * i / 11 for i in range(1, 12)]
# Curve D, k = 0.5, 1000.3 cycles a bin, summed by hand from SPLIT_EXPECTED.
SPLIT_DAMAGE = 0.01509497938


@pytest.mark.parametrize("size", [1000.3, 1, 0.1, 7.7, 1e-3, 3.3e5])
def test_fractional_counts_reach_plateau_at_every_scale(size):
    edges = edges_for_counts(SPLIT_EDGES, SPLIT_COUNTS, [size] * 20)
    assert edges[9] == 10
    _close(edges, SPLIT_EXPECTED, rel=1e-12)


def test_fractional_counts_damage_and_fit():
    requested = [1000.3] * 20
    edges = edges_for_counts(SPLIT_EDGES, SPLIT_COUNTS, requested)
    assert histogram_damage(edges, requested, 0.5, CURVE_D_CP) == pytest.approx(
        SPLIT_DAMAGE, rel=1e-9
    )
    # The re-binned damage range holds the original damage, so the fit exists.
    target = histogram_damage(SPLIT_EDGES, SPLIT_COUNTS, 0.5, CURVE_D_CP)
    k = fit_representative_factor(edges, requested, target, CURVE_D_CP)
    assert histogram_damage(edges, requested, k, CURVE_D_CP) == pytest.approx(target, rel=1e-9)


def test_explicit_zero_bin_takes_the_empty_interval():
    requested = [1000.3] * 9 + [0] + [1000.3] * 11
    edges = edges_for_counts(SPLIT_EDGES, SPLIT_COUNTS, requested)
    assert edges[9:11] == [10, 90]
    _close(edges[:10] + edges[11:], SPLIT_EXPECTED, rel=1e-12)


def test_numpy_integer_and_pandas_inputs_are_accepted():
    np = pytest.importorskip("numpy")
    pd = pytest.importorskip("pandas")
    edges = edges_for_counts(
        np.array([0, 10, 20], dtype=np.int32),
        pd.Series([1, 1], dtype="int32"),
        np.array([1, 1, 2], dtype=np.int32),
    )
    assert edges == [0, 5, 10, 20]
    assert histogram_damage([0, 100], [1e6], np.int32(1), CURVE_D_CP) > 0


def _bad_sequences():
    np = pytest.importorskip("numpy")
    pd = pytest.importorskip("pandas")
    return [
        [1.0, float("nan")],
        [1.0, None],
        [1.0, True],
        [np.timedelta64(1, "s"), 1.0],
        np.array([1, 2], dtype="timedelta64[s]"),
        np.array(["2026-01-01", "2026-01-02"], dtype="datetime64[D]"),
        [1.0, 1j],
        ["1", "2"],
        np.ma.masked_array([1.0, 2.0], mask=[False, True]),
        pd.Series([float("nan"), float("nan")]),
        [[1.0, 1.0]],
    ]


@pytest.mark.parametrize("which", ["edges", "counts", "new_counts"])
def test_edges_for_counts_refuses_bad_sequences(which):
    for bad in _bad_sequences():
        args = {"edges": [0, 10, 20], "counts": [1, 1], "new_counts": [1, 1]}
        args[which] = bad
        with pytest.raises(ValueError):
            edges_for_counts(**args)


@pytest.mark.parametrize(
    "bad", [True, float("nan"), None, "0.5", 0.5j, "np.timedelta64"]
)
def test_damage_scalars_refused(bad):
    np = pytest.importorskip("numpy")
    if bad == "np.timedelta64":
        bad = np.timedelta64(1, "s")
    with pytest.raises((TypeError, ValueError)):
        histogram_damage([0, 100], [1e6], bad, CURVE_D_CP)
    with pytest.raises((TypeError, ValueError)):
        cumulative_fraction(bad, [0, 100], [1e6])

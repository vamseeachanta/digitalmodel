# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic quantiles, not measured current data or a random-sample MLE fit.

Source: NIST/SEMATECH e-Handbook of Statistical Methods, section 1.3.6.6.8,
Weibull Distribution, online edition accessed 2026-10-22:
https://www.itl.nist.gov/div898/handbook/eda/section3/eda3668.htm
The module accepts exceedance/speed pairs. CDF values therefore become 1-F.
Shape, scale and all probabilities below are invented test inputs.
"""

import math

import pytest

from digitalmodel.subsea.pipeline.free_span.weibull_current import (
    extrapolate_current,
    fit_weibull_current,
)


@pytest.fixture
def known_weibull_pairs():
    """Fixed uniform variates F=[.1,.3,.7,.95], shape k=2, scale c=1.5 m/s.

    Inverse transform x=1.5*sqrt(-ln(1-F)); the fit receives P=1-F.
    These exact quantile pairs contain no sampling noise. This is not a claim
    that a four-observation statistical estimator recovers population parameters.
    """
    uniform = [0.1, 0.3, 0.7, 0.95]
    speeds = [1.5 * math.sqrt(-math.log1p(-value)) for value in uniform]
    return [1.0 - value for value in uniform], speeds


def test_fit_recovers_both_known_tail_shapes(known_weibull_pairs):
    """ln(-ln P)=2*ln(x)-2*ln(1.5), so each two-point slope is 2.

    Source: NIST section 1.3.6.6.8, survival function, rearranged by hand.
    Relative 1e-12 permits log and inverse-transform round-off only.
    """
    probs, speeds = known_weibull_pairs
    result = fit_weibull_current(probs, speeds)
    assert result.k_upper == pytest.approx(2.0, rel=1e-12)
    assert result.k_lower == pytest.approx(2.0, rel=1e-12)
    assert result.exceedance_probs == probs
    assert result.current_speeds == speeds


@pytest.mark.parametrize("cdf,expected", [(0.01, 0.1503770450), (0.99, 3.2189490394)])
def test_extrapolate_both_tails_hand_quantiles(known_weibull_pairs, cdf, expected):
    """NIST percent-point function: x=c*(-ln(1-F))^(1/k).

    F=.01: -ln(.99)=.010050335854; sqrt=.100251363350; x=.150377045025.
    F=.99: -ln(.01)=4.605170185988; sqrt=2.145966026289; x=3.218949039434.
    The API uses survival P=.99/.01, not the CDF F=.01/.99.
    Absolute 1e-10 covers the displayed hand-value rounding. These are
    probabilities per observation; no unprovided occurrence rate is assumed.
    """
    probs, speeds = known_weibull_pairs
    actual = extrapolate_current(probs, speeds, 1.0 - cdf)
    assert isinstance(actual, float)
    assert actual == pytest.approx(expected, abs=1e-10)


def test_vector_targets_match_two_independent_hand_values(known_weibull_pairs):
    """Same hand quantiles as above, in reverse order to exercise vector dispatch."""
    probs, speeds = known_weibull_pairs
    assert extrapolate_current(probs, speeds, [0.01, 0.99]) == pytest.approx(
        [3.2189490394, 0.1503770450], abs=1e-10
    )


def test_upper_tail_with_repeated_interior_exceedance():
    # The empty bin at 3 to 4 m/s does not enter the fit to 5 and 6 m/s.
    actual = extrapolate_current(
        [0.9, 0.7, 0.4, 0.4, 0.1, 0.02], [1, 2, 3, 4, 5, 6], 0.01
    )
    assert actual == pytest.approx(6.346304, abs=5e-7)


def test_intermediate_interpolation_reproduces_unordered_observations():
    probs = [0.3, 0.01, 0.8, 0.1, 0.5]
    speeds = [3.0, 5.0, 1.0, 4.0, 2.0]
    assert extrapolate_current(probs, speeds, probs) == pytest.approx(speeds)


@pytest.mark.parametrize("target,expected", [(0.1, 5.0), (0.4, 4.0)])
def test_observed_speed_with_repeated_probability(target, expected):
    probs = [0.95, 0.8, 0.4, 0.4, 0.1, 0.05, 0.01]
    assert extrapolate_current(probs, range(1, 8), target) == expected


def test_interpolation_uses_max_speed_at_repeated_probability():
    probs = [2**-x for x in [1, 2, 3, 3, 4, 5, 6]]
    # In x = -log2(P), retaining the higher speed gives interior knots
    # (2, 2), (3, 4), (4, 5), (5, 6). The PCHIP slopes at 3 and 4
    # are the harmonic mean 4/3 and 1, respectively. The midpoint is
    # (4 + 5)/2 + (4/3 - 1)/8 = 109/24 m/s.
    actual = extrapolate_current(probs, range(1, 8), 2**-3.5)
    assert actual == pytest.approx(109 / 24, rel=1e-12)


def test_log_probability_pchip_at_off_knot_midpoint():
    probs = [2**-x for x in range(1, 6)]
    # In x = -log2(P), the slopes at 2 and 3 are 0 and 1.5.
    # The cubic midpoint is (2 + 3)/2 + (0 - 1.5)/8 = 37/16 m/s.
    actual = extrapolate_current(probs, [1, 2, 3, 6, 8], 2**-2.5)
    assert actual == pytest.approx(37 / 16)


def test_three_observations_join_the_two_weibull_tails():
    # With x = -log2(P), the lower tail is U=x and the upper tail U=x**2/2.
    actual = extrapolate_current(
        [0.5, 0.25, 0.0625], [1.0, 2.0, 8.0], [0.125, 0.25, 0.75]
    )
    assert actual == pytest.approx([4.5, 2.0, -math.log2(0.75)])


@pytest.mark.parametrize(
    "probs,speeds", [([], []), ([0.5], [1.0]), ([0.5, 0.0], [1.0, 2.0])]
)
def test_fit_requires_two_positive_exceedance_pairs(probs, speeds):
    """Two distinct pairs are the minimum for a two-point logarithmic slope."""
    with pytest.raises(ValueError, match="At least 2"):
        fit_weibull_current(probs, speeds)


@pytest.mark.parametrize("bad", [1.0, 1.1, -0.1])
@pytest.mark.parametrize("operation", [fit_weibull_current, extrapolate_current])
def test_refuses_probability_outside_open_interval(bad, operation):
    args = ([bad, 0.5, 0.1], [1.0, 2.0, 3.0])
    if operation is extrapolate_current:
        args += (0.01,)
    with pytest.raises(ValueError, match=r"probabilities.*in \(0, 1\)"):
        operation(*args)


@pytest.mark.parametrize(
    "probs,tail",
    [
        ([0.9, 0.5, 0.1, 0.1], "Upper"),
        ([0.9, 0.9, 0.5, 0.1], "Lower"),
        ([0.5, 0.5], "Upper"),
    ],
)
@pytest.mark.parametrize("operation", [fit_weibull_current, extrapolate_current])
def test_refuses_tied_tail_probabilities(probs, tail, operation):
    speeds = list(range(1, len(probs) + 1))
    args = (probs, speeds)
    if operation is extrapolate_current:
        args += (0.01,)
    with pytest.raises(ValueError, match=f"{tail} tail.*distinct.*probabilities"):
        operation(*args)


def test_fit_omits_zero_exceedance_row(known_weibull_pairs):
    probs, speeds = known_weibull_pairs
    result = fit_weibull_current(probs + [0.0], speeds + [10.0])
    assert result.exceedance_probs == probs
    assert result.current_speeds == speeds
    assert result.k_upper == pytest.approx(2.0, rel=1e-12)
    assert result.k_lower == pytest.approx(2.0, rel=1e-12)


def test_fit_refuses_mismatched_lengths():
    with pytest.raises(ValueError, match="Length mismatch"):
        fit_weibull_current([0.9, 0.1], [1.0])


@pytest.mark.xfail(
    strict=True,
    raises=ZeroDivisionError,
    reason="Constant sample divides by zero instead of refusing it",
)
def test_fit_refuses_constant_sample():
    """Equal speeds give ln(x2/x1)=0: no finite Weibull shape is identifiable."""
    with pytest.raises(ValueError):
        fit_weibull_current([0.9, 0.1], [1.0, 1.0])


@pytest.mark.parametrize(
    "field,bad",
    [
        ("probability", math.nan),
        ("probability", math.inf),
        ("probability", -math.inf),
        pytest.param(
            "speed",
            math.nan,
            marks=pytest.mark.xfail(strict=True, reason="NaN speed produces NaN shape"),
        ),
        ("speed", math.inf),
        ("speed", -math.inf),
    ],
)
def test_fit_refuses_nonfinite_pairs(known_weibull_pairs, bad, field):
    """A nonfinite pair cannot define a real-valued distribution, even if filtered."""
    probs, speeds = known_weibull_pairs
    (probs if field == "probability" else speeds)[0] = bad
    with pytest.raises(ValueError):
        fit_weibull_current(probs, speeds)


@pytest.mark.parametrize(
    "bad",
    [
        0.0,
        1.0,
        -0.1,
        1.1,
        pytest.param(
            math.nan,
            marks=pytest.mark.xfail(
                strict=True, reason="NaN target produces NaN current"
            ),
        ),
        math.inf,
        -math.inf,
    ],
)
def test_extrapolate_refuses_invalid_target(known_weibull_pairs, bad):
    """Survival probabilities must be finite and strictly inside (0,1)."""
    probs, speeds = known_weibull_pairs
    with pytest.raises(ValueError):
        extrapolate_current(probs, speeds, bad)

"""Independent hand checks for the 1D tolerance stack-up (#8063).

Reference chain: three dimensions in mm, 50.00 +/- 0.10, 30.00 +/- 0.05 and
24.00 +/- 0.03 removed from the pair, giving a nominal gap of 56.00 mm. Every
tolerance is a test input; no drawing, process or standard table is involved.
"""

import math

import pytest

from digitalmodel.structural.tolerance_stackup import (
    Dimension,
    capability_indices,
    rss_tolerance,
    tolerance_stackup_1d,
    worst_case_limits,
)

EXACT = {"rel": 1e-12}


@pytest.fixture
def chain():
    return (
        Dimension(name="A", nominal=50.0, plus_tolerance=0.10, minus_tolerance=0.10),
        Dimension(name="B", nominal=30.0, plus_tolerance=0.05, minus_tolerance=0.05),
        Dimension(name="C", nominal=24.0, plus_tolerance=0.03, minus_tolerance=0.03, sense=-1),
    )


def test_nominal_gap_and_worst_case_by_hand(chain):
    """50 + 30 - 24 = 56.00; worst case +/- (0.10 + 0.05 + 0.03) = 0.18."""
    low, high, nominal = worst_case_limits(chain)
    assert nominal == pytest.approx(56.0, **EXACT)
    assert high == pytest.approx(56.18, **EXACT)
    assert low == pytest.approx(55.82, **EXACT)


def test_rss_closed_form(chain):
    """RSS = sqrt(0.10^2 + 0.05^2 + 0.03^2) = 0.11575836902 mm."""
    expected = math.sqrt(0.10**2 + 0.05**2 + 0.03**2)
    assert rss_tolerance(chain) == pytest.approx(expected, **EXACT)
    r = tolerance_stackup_1d(chain, method="rss")
    assert r.rss_tolerance == pytest.approx(expected, **EXACT)
    assert r.rss_min == pytest.approx(56.0 - expected, **EXACT)
    assert r.rss_max == pytest.approx(56.0 + expected, **EXACT)
    # RSS is never wider than worst case for the same chain.
    assert r.rss_tolerance < (r.worst_case_max - r.worst_case_min) / 2


def test_sense_sign_affects_the_limits_not_the_rss(chain):
    """A removed dimension shifts the gap; its tolerance still adds in RSS."""
    flipped = tuple(
        Dimension(
            name=d.name,
            nominal=d.nominal,
            plus_tolerance=d.plus_tolerance,
            minus_tolerance=d.minus_tolerance,
            sense=-d.sense,
        )
        for d in chain
    )
    assert rss_tolerance(flipped) == pytest.approx(rss_tolerance(chain), **EXACT)
    assert worst_case_limits(flipped)[2] == pytest.approx(-56.0, **EXACT)


def test_asymmetric_tolerance_is_converted_to_equal_bilateral(chain):
    """20.00 +0.10/-0.00 has a mean 0.05 above nominal and a half-width 0.05."""
    dims = (
        Dimension(name="A", nominal=20.0, plus_tolerance=0.10, minus_tolerance=0.0),
        Dimension(name="B", nominal=10.0, plus_tolerance=0.04, minus_tolerance=0.04),
    )
    low, high, nominal = worst_case_limits(dims)
    assert nominal == pytest.approx(30.0, **EXACT)
    assert high == pytest.approx(30.14, **EXACT)
    assert low == pytest.approx(29.96, **EXACT)
    r = tolerance_stackup_1d(dims, method="rss")
    assert r.mean_gap == pytest.approx(30.05, **EXACT)
    assert r.rss_tolerance == pytest.approx(math.sqrt(0.05**2 + 0.04**2), **EXACT)
    assert r.rss_min == pytest.approx(30.05 - r.rss_tolerance, **EXACT)


def test_capability_indices_by_hand():
    """Cp = (USL-LSL)/(6 sigma), Cpk = min distance / (3 sigma)."""
    c = capability_indices(
        mean=56.02, sigma=0.04, lower_spec_limit=55.85, upper_spec_limit=56.15
    )
    assert c.cp == pytest.approx(0.30 / 0.24, **EXACT)
    assert c.cpk == pytest.approx(0.13 / 0.12, **EXACT)
    assert c.cpk < c.cp


def test_capability_is_symmetric_when_centred():
    c = capability_indices(
        mean=56.0, sigma=0.05, lower_spec_limit=55.85, upper_spec_limit=56.15
    )
    assert c.cp == pytest.approx(c.cpk, **EXACT)
    assert c.cp == pytest.approx(0.30 / 0.30, **EXACT)


def test_monte_carlo_converges_to_the_rss_limits_at_a_fixed_seed(chain):
    """Normal dimensions at tolerance = 3 sigma: 3 x sample sigma ~ RSS."""
    r = tolerance_stackup_1d(chain, method="monte_carlo", samples=200_000, seed=20260101)
    mc = r.monte_carlo
    assert mc is not None
    assert mc.samples == 200_000
    assert mc.mean == pytest.approx(56.0, abs=1e-3)
    assert 3 * mc.standard_deviation == pytest.approx(r.rss_tolerance, rel=0.01)
    assert mc.percentiles["50.0"] == pytest.approx(56.0, abs=2e-3)
    assert mc.percentiles["0.135"] == pytest.approx(r.rss_min, rel=1e-2)
    assert mc.percentiles["99.865"] == pytest.approx(r.rss_max, rel=1e-2)


def test_monte_carlo_is_reproducible_at_a_seed_and_moves_without_one(chain):
    a = tolerance_stackup_1d(chain, method="monte_carlo", samples=20_000, seed=7)
    b = tolerance_stackup_1d(chain, method="monte_carlo", samples=20_000, seed=7)
    assert a.monte_carlo.mean == b.monte_carlo.mean
    assert a.monte_carlo.percentiles == b.monte_carlo.percentiles


def test_uniform_dimensions_give_the_published_variance(chain):
    """A uniform tolerance band has sigma = half-width/sqrt(3)."""
    dims = tuple(
        Dimension(
            name=d.name,
            nominal=d.nominal,
            plus_tolerance=d.plus_tolerance,
            minus_tolerance=d.minus_tolerance,
            sense=d.sense,
            distribution="uniform",
        )
        for d in chain
    )
    r = tolerance_stackup_1d(dims, method="monte_carlo", samples=200_000, seed=11)
    expected_sigma = math.sqrt(sum((d.plus_tolerance**2) / 3 for d in dims))
    assert r.monte_carlo.standard_deviation == pytest.approx(expected_sigma, rel=0.02)


def test_out_of_specification_fraction_and_capability_from_the_sample(chain):
    r = tolerance_stackup_1d(
        chain,
        method="monte_carlo",
        samples=100_000,
        seed=3,
        lower_spec_limit=55.90,
        upper_spec_limit=56.10,
    )
    mc = r.monte_carlo
    assert 0.0 < mc.fraction_out_of_specification < 0.02
    assert mc.percent_out_of_specification == pytest.approx(
        100 * mc.fraction_out_of_specification, **EXACT
    )
    assert r.capability is not None
    assert r.capability.cpk == pytest.approx(
        min(
            (56.10 - mc.mean) / (3 * mc.standard_deviation),
            (mc.mean - 55.90) / (3 * mc.standard_deviation),
        ),
        **EXACT,
    )


def test_worst_case_method_reports_no_monte_carlo_or_capability(chain):
    r = tolerance_stackup_1d(chain, method="worst_case")
    assert r.monte_carlo is None
    assert r.capability is None
    assert r.method == "worst_case"
    assert r.worst_case_max == pytest.approx(56.18, **EXACT)


def test_worst_case_limits_are_reported_by_every_method(chain):
    for method in ("worst_case", "rss", "monte_carlo"):
        r = tolerance_stackup_1d(chain, method=method, samples=2000, seed=1)
        assert r.worst_case_min == pytest.approx(55.82, **EXACT)
        assert r.worst_case_max == pytest.approx(56.18, **EXACT)
        assert r.nominal_gap == pytest.approx(56.0, **EXACT)


def test_screening_notice_and_empty_review_block(chain):
    r = tolerance_stackup_1d(chain, method="rss")
    assert r.review_block == ()
    assert any("screen" in note.lower() for note in r.notes)
    assert any("ASME Y14.5" in note for note in r.notes)


def test_unknown_method_and_distribution_are_refused(chain):
    with pytest.raises(ValueError, match="method"):
        tolerance_stackup_1d(chain, method="six_sigma")
    bad = (Dimension(name="A", nominal=1.0, plus_tolerance=0.1, minus_tolerance=0.1,
                     distribution="triangular"),)
    with pytest.raises(ValueError, match="distribution"):
        tolerance_stackup_1d(bad, method="monte_carlo", samples=100, seed=1)


def test_empty_chain_and_zero_tolerance_chain_are_refused(chain):
    with pytest.raises(ValueError, match="dimension_chain"):
        tolerance_stackup_1d((), method="rss")
    zero = (Dimension(name="A", nominal=1.0, plus_tolerance=0.0, minus_tolerance=0.0),)
    with pytest.raises(ValueError, match="tolerance"):
        tolerance_stackup_1d(zero, method="monte_carlo", samples=100, seed=1)


def test_invalid_dimension_inputs_are_refused():
    for kwargs in (
        {"nominal": math.nan, "plus_tolerance": 0.1, "minus_tolerance": 0.1},
        {"nominal": 1.0, "plus_tolerance": -0.1, "minus_tolerance": 0.1},
        {"nominal": 1.0, "plus_tolerance": 0.1, "minus_tolerance": math.inf},
        {"nominal": True, "plus_tolerance": 0.1, "minus_tolerance": 0.1},
    ):
        with pytest.raises(ValueError):
            tolerance_stackup_1d(
                (Dimension(name="A", sense=1, **kwargs),), method="worst_case"
            )
    with pytest.raises(ValueError, match="sense"):
        tolerance_stackup_1d(
            (Dimension(name="A", nominal=1.0, plus_tolerance=0.1,
                       minus_tolerance=0.1, sense=0),),
            method="worst_case",
        )
    with pytest.raises(ValueError, match="sigma_factor"):
        tolerance_stackup_1d(
            (Dimension(name="A", nominal=1.0, plus_tolerance=0.1,
                       minus_tolerance=0.1, sigma_factor=0.0),),
            method="monte_carlo",
            samples=100,
            seed=1,
        )


def test_specification_limits_must_be_ordered(chain):
    with pytest.raises(ValueError, match="spec"):
        tolerance_stackup_1d(
            chain,
            method="monte_carlo",
            samples=100,
            seed=1,
            lower_spec_limit=56.2,
            upper_spec_limit=55.8,
        )


def test_samples_are_bounded(chain):
    with pytest.raises(ValueError, match="samples"):
        tolerance_stackup_1d(chain, method="monte_carlo", samples=0, seed=1)
    with pytest.raises(ValueError, match="samples"):
        tolerance_stackup_1d(chain, method="monte_carlo", samples=10**9, seed=1)


def test_result_names_every_dimension_contribution(chain):
    r = tolerance_stackup_1d(chain, method="rss")
    assert [c.name for c in r.contributions] == ["A", "B", "C"]
    # Contribution to the variance, largest first in the sorted view.
    total = sum(c.variance_share for c in r.contributions)
    assert total == pytest.approx(1.0, rel=1e-12)
    assert r.governing_contribution.name == "A"

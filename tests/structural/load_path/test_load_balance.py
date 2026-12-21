# ABOUTME: Tests for strip-mass, reaction-balance and load-sharing checks with synthetic numbers
"""Synthetic load-balance checks."""

import pytest

from digitalmodel.structural.load_balance import (
    explain_gap, load_sharing, reaction_balance, strip_mass_summary, vertical_component,
    within_print_precision,
)


def test_strip_mass_summary_against_reference():
    s = strip_mass_summary([(10.0, 1.0), (30.0, 3.0), (60.0, 5.0)], reference_total=100.0, reference_cog=4.0)
    assert s.total == 100.0 and s.n == 3
    assert s.cog == pytest.approx(4.0)
    assert s.mass_error == 0 and s.cog_error == pytest.approx(0.0)


def test_strip_mass_summary_rejects_empty_and_zero():
    with pytest.raises(ValueError):
        strip_mass_summary([])
    with pytest.raises(ValueError):
        strip_mass_summary([(0.0, 1.0)])


@pytest.mark.parametrize("value,printed,ok", [(1234.54, 1234.5, True), (1234.56, 1234.5, False),
                                              (0.0, 0.0, True), (987.65, 987.65, True)])
def test_within_print_precision(value, printed, ok):
    assert within_print_precision(value, printed) is ok


def test_reaction_balance_force_and_centroid():
    b = reaction_balance(applied=-1000.0, reactions=[300.0, 690.0], applied_x=5.0, reaction_x=[0.0, 10.0])
    assert b.force_residual == pytest.approx(-10.0)
    assert b.force_residual_pct == pytest.approx(-1.0)
    assert b.reaction_centroid == pytest.approx(6900.0 / 990.0)
    assert not b.ok(force_tol_pct=0.5)
    assert b.ok(force_tol_pct=2.0)
    assert not b.ok(force_tol_pct=2.0, centroid_tol=0.5)


def test_reaction_balance_length_mismatch():
    with pytest.raises(ValueError):
        reaction_balance(-1.0, [1.0], reaction_x=[0.0, 1.0])


def test_sling_vertical_component_and_load_sharing():
    legs = [vertical_component(100.0, 60.0)] * 2
    assert legs[0] == pytest.approx(50.0)
    s = load_sharing([40.0, 60.0], legs, applied=100.0)
    assert s.a_minus_b == pytest.approx(0.0)
    assert s.shares_a == pytest.approx((0.4, 0.6))
    assert s.b_minus_applied == pytest.approx(0.0)


def test_explain_gap_ranks_single_and_pairs():
    hits = explain_gap(12.0, {"missing member": 7.0, "rounding": 0.2, "buoyancy": 5.0}, tol=0.5)
    assert hits[0][0] == "missing member + buoyancy"
    assert hits[0][1] == pytest.approx(0.0)

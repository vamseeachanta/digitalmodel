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


def test_moments_are_computed_before_division_without_integer_wrap():
    import numpy as np

    m, x = np.int16(3000), np.int16(20)
    assert strip_mass_summary([(m, x)]).cog == 20
    b = reaction_balance(-3000, [m], 20, [x])
    assert b.reaction_centroid == 20
    assert b.moment_residual == 0  # -60000 + 60000


@pytest.mark.parametrize("bad", [True, None, "1", float("nan"), float("inf")])
def test_reject_unusable_load_readings(bad):
    for call in (
        lambda: strip_mass_summary([(100, 0), (bad, 10)]),
        lambda: strip_mass_summary([(100, bad)]),
        lambda: reaction_balance(-100, [99, bad]),
        lambda: reaction_balance(-100, [100], 0, [bad]),
        lambda: reaction_balance(-100, [99]).ok(force_tol_pct=bad),
        lambda: vertical_component(bad, 60),
        lambda: vertical_component(100, bad),
        lambda: load_sharing([99, bad], [100]),
        lambda: within_print_precision(bad, 1),
        lambda: explain_gap(1, {"item": bad}, 0),
    ):
        with pytest.raises((TypeError, ValueError), match="finite|real|nonnegative"):
            call()


def test_negative_strip_cannot_move_centre_outside_strips():
    with pytest.raises(ValueError, match="mass"):
        strip_mass_summary([(100, 0), (-20, 10)])
    with pytest.raises(ValueError, match="reference_total"):
        strip_mass_summary([(100, 0)], reference_total=-100)


def test_centroid_check_requires_both_positions():
    for b in (reaction_balance(-100, [100]), reaction_balance(-100, [100], 4),
              reaction_balance(-100, [100], reaction_x=[4])):
        assert b.ok()
        assert not b.ok(centroid_tol=0.1)
    assert reaction_balance(-100, [100], 4, [4]).ok(centroid_tol=0)


def test_invalid_reaction_evidence_cannot_pass():
    with pytest.raises(ValueError, match="reactions"):
        reaction_balance(-100, [])
    with pytest.raises(TypeError, match="centroid_tol"):
        reaction_balance(-100, [100], 0, [0.9]).ok(centroid_tol=True)


@pytest.mark.parametrize("level", [[], [120, -20], [0, 0]])
def test_shares_require_nonempty_magnitudes_and_positive_denominator(level):
    with pytest.raises(ValueError):
        load_sharing(level, [100], 100)
    with pytest.raises(ValueError):
        load_sharing([100], [], 100)


def test_sling_projection_rejects_impossible_tension_and_inclination():
    with pytest.raises(ValueError):
        vertical_component(-100, 60)
    with pytest.raises(ValueError):
        vertical_component(100, 360)
    assert vertical_component(100, -60) == pytest.approx(50)


def test_print_precision_uses_significant_digits_of_the_reading():
    assert not within_print_precision(96, 100, 2)
    assert not within_print_precision(9e-6, 0)
    assert within_print_precision(99.99, 100, 2)
    assert not within_print_precision(-9.9996, -10, 5)


def test_gap_ranking_cannot_hide_exact_match_behind_nan():
    with pytest.raises(ValueError, match="candidate"):
        explain_gap(12, {"a": 8, "b": float("nan"), "c": 12}, 5)
    assert explain_gap(12, {"a": 8, "c": 12}, 5) == [("c", 0), ("a", 4)]


@pytest.mark.parametrize("bad", [b"40", bytearray(b"40"), {40: 10, 60: 20}])
def test_reaction_readings_are_not_character_codes_or_mapping_keys(bad):
    # ASCII 52 + 48 and keys 40 + 60 both falsely balance 100.
    assert not reaction_balance(-100, [40]).ok()
    with pytest.raises((TypeError, ValueError), match="reactions"):
        reaction_balance(-100, bad)
    with pytest.raises((TypeError, ValueError), match="reaction_x"):
        reaction_balance(-100, [50, 50], 50, bad)


@pytest.mark.parametrize("bad", [b"40", {40: 10, 60: 20}])
def test_strip_and_sling_readings_require_numeric_sequences(bad):
    # A 40 kN reading against 100 kN leaves a 60 kN deficit.
    assert load_sharing([40], [100]).a_minus_b == -60
    with pytest.raises((TypeError, ValueError), match="level_a"):
        load_sharing(bad, [100])
    with pytest.raises((TypeError, ValueError), match="level_b"):
        load_sharing([100], bad)
    with pytest.raises((TypeError, ValueError), match="strip"):
        strip_mass_summary([bad])


def test_strip_keys_are_not_mass_and_position_pairs():
    # Iterating the two keys invents 1 + 3 = 4 units of mass.
    with pytest.raises(TypeError, match="strips"):
        strip_mass_summary({(1, 2): 30, (3, 4): 70})


def test_numeric_buffer_preserves_reaction_values():
    from array import array

    assert reaction_balance(-100, memoryview(array("d", [60, 40]))).ok()
    with pytest.raises(TypeError, match="reactions"):
        reaction_balance(-100, memoryview(b"40"))

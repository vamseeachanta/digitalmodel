"""Hand checks for the pushover load-factor summary (#3840 item 4, first step).

RSR definition: API RP 2A-WSD 21st ed. (2000), Section 17 commentary C17.6.2:
ultimate lateral load-carrying capacity over the 100-year environmental
lateral loading. A pushover that scales a reference lateral load P_ref by a
load factor lambda collapses at lambda_peak * P_ref, so
RSR = lambda_peak * P_ref / P_100.
"""

import math

import pytest

from digitalmodel.technical_safety.collapse_summary import (
    summarise_load_factor_curve,
)

# Hand-made curve: rises to 2.10 at step 5, then unloads.
STEPS = [0, 1, 2, 3, 4, 5, 6, 7]
LAMBDA = [0.0, 0.5, 1.0, 1.5, 1.9, 2.10, 2.05, 1.60]


def test_reference_equals_design_load_rsr_is_peak_factor():
    s = summarise_load_factor_curve(
        LAMBDA, steps=STEPS,
        reference_base_shear_n=10.0e6, design_base_shear_n=10.0e6,
    )
    assert s.peak_load_factor == 2.10
    assert s.peak_step == 5
    assert s.reserve_strength_ratio == pytest.approx(2.10, rel=1e-12)
    assert s.collapse_reached is True
    assert s.status == "collapse_reached"
    assert s.final_load_factor == 1.60


def test_reference_load_above_design_scales_rsr():
    # P_ref = 12.5 MN, P_100 = 10.0 MN: RSR = 2.10 * 1.25 = 2.625
    s = summarise_load_factor_curve(
        LAMBDA, reference_base_shear_n=12.5e6, design_base_shear_n=10.0e6,
    )
    assert s.reserve_strength_ratio == pytest.approx(2.625, rel=1e-12)
    assert s.peak_step == 5  # step defaults to the index


def test_peak_at_last_step_is_lower_bound_not_collapse():
    s = summarise_load_factor_curve(
        [0.0, 0.8, 1.4, 1.7],
        reference_base_shear_n=10.0e6, design_base_shear_n=10.0e6,
    )
    assert s.collapse_reached is False
    assert s.status == "lower_bound"
    assert s.reserve_strength_ratio == pytest.approx(1.7)
    assert "not established" in s.note


@pytest.mark.parametrize(
    "kwargs, match",
    [
        (dict(load_factors=[0.0]), "at least 2"),
        (dict(load_factors=[0.0, math.nan]), "finite"),
        (dict(load_factors=[0.0, 0.0]), "peak load factor"),
        (dict(load_factors=[0.0, 1.0], steps=[0]), "same length"),
        (dict(load_factors=[0.0, 1.0], steps=[1, 1]), "strictly increasing"),
        (dict(load_factors=[0.0, 1.0], reference_base_shear_n=0.0), "positive"),
        (dict(load_factors=[0.0, 1.0], design_base_shear_n=-1.0), "positive"),
        (dict(load_factors=[0.0, True]), "number"),
    ],
)
def test_refuses_bad_input(kwargs, match):
    base = dict(reference_base_shear_n=10.0e6, design_base_shear_n=10.0e6)
    base.update(kwargs)
    with pytest.raises(ValueError, match=match):
        summarise_load_factor_curve(**base)

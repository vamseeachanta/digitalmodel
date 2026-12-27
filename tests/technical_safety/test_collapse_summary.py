"""Hand checks for the pushover load-factor summary (#3840 item 4, first step).

RSR definition: API RP 2A-WSD 21st ed. (2000), Sec. 17.5.2:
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


def test_citation_names_section_17_5_2():
    s = summarise_load_factor_curve(
        [0.0, 2.0, 1.0],
        reference_base_shear_n=1e7, design_base_shear_n=1e7,
    )
    assert "Sec. 17.5.2" in s.citation
    assert "Table 17.5.2b" in s.citation
    assert "C17.6.2" not in s.citation


@pytest.mark.parametrize(
    "lam, peak_step, last_step",
    [([0.0, 1.0, 2.0, 2.0], 2, 3), ([0.0, 1.0, 2.0, 2.0, 2.0], 2, 4),
     ([2.0, 2.0], 0, 1)],
)
def test_plateau_at_peak_is_lower_bound_with_true_note(lam, peak_step, last_step):
    s = summarise_load_factor_curve(
        lam, reference_base_shear_n=1e7, design_base_shear_n=1e7,
    )
    assert s.status == "lower_bound"
    assert s.collapse_reached is False
    assert s.peak_step == peak_step
    assert f"first reached at step {peak_step}" in s.note
    assert f"(last step {last_step})" in s.note


def test_peak_step_is_the_label_not_the_index():
    s = summarise_load_factor_curve(
        LAMBDA, steps=[10 * i for i in range(len(LAMBDA))],
        reference_base_shear_n=1e7, design_base_shear_n=1e7,
    )
    assert s.peak_index == 5
    assert s.peak_step == 50.0
    assert "after step 50" in s.note


def test_dip_exactly_one_ulp_below_peak_counts_as_unloading():
    s = summarise_load_factor_curve(
        [0.0, 2.0, math.nextafter(2.0, 0.0)],
        reference_base_shear_n=1e7, design_base_shear_n=1e7,
    )
    assert s.status == "collapse_reached"


def test_numpy_int32_and_series_inputs():
    np = pytest.importorskip("numpy")
    s = summarise_load_factor_curve(
        np.array([0, 1, 3, 2], dtype=np.int32),
        steps=np.array([0, 5, 10, 15], dtype=np.int32),
        reference_base_shear_n=np.int32(12),
        design_base_shear_n=np.int32(10),
    )
    assert s.peak_step == 10.0
    assert s.reserve_strength_ratio == pytest.approx(3.6, rel=1e-12)


@pytest.mark.parametrize(
    "lam, p_ref, p_100",
    [([0.0, 1e308], 2.0, 1.0), ([0.0, 1.0], 1.0, 5e-324),
     ([0.0, 0.25], 5e-324, 1.0)],
)
def test_non_finite_or_zero_rsr_is_refused(lam, p_ref, p_100):
    with pytest.raises(ValueError, match="reserve strength ratio"):
        summarise_load_factor_curve(
            lam, reference_base_shear_n=p_ref, design_base_shear_n=p_100,
        )


@pytest.mark.parametrize("values", [{0: 0, 1: 1.8, 2: 1.1}, bytes([0, 2, 1])])
def test_load_factors_must_be_values(values):
    with pytest.raises(ValueError, match="load_factors"):
        summarise_load_factor_curve(values, reference_base_shear_n=1e7, design_base_shear_n=1e7)


def test_rehardening_uses_global_peak():
    from digitalmodel.technical_safety import collapse_summary

    result = summarise_load_factor_curve(
        [0, 1.2, 1, 1.8], reference_base_shear_n=1e7, design_base_shear_n=1e7
    )
    assert result.reserve_strength_ratio == 1.8
    assert result.status == "lower_bound"
    assert "global maximum" in collapse_summary.__doc__

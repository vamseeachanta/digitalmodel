"""Synthetic panel and CFD refinement studies."""

import math

import pytest

from digitalmodel.verification import mesh_independence


def test_panel_load_matches_independent_calculation():
    # Synthetic integrated load (kN) with first-order panel error, h in m.
    # An independent in-house calculation gives intercept 40 and log-error
    # slope 1. Its pair percentages use the coarser load as the denominator.
    h = [1, 0.5, 0.25, 0.125]
    loads = [40 + size for size in h]
    study = mesh_independence(h, loads, target_gci_pct=1.0)
    assert study.h == (0.125, 0.25, 0.5, 1)
    assert study.p == pytest.approx(1)
    assert study.f_ext == pytest.approx(40)
    # The independent pair estimate applies the correction to the coarse
    # load. Slater applies it from the fine load in the opposite direction.
    correction = 40.375 - loads[-2]
    assert study.f_ext == pytest.approx(loads[-1] - correction)
    coarse_basis = [1.524390243902439, 0.771604938271605, 0.388198757763975]
    fine_basis = [
        pct * coarse / fine
        for pct, coarse, fine in zip(coarse_basis, loads[:-1], loads[1:], strict=True)
    ]
    assert study.gci_pct == pytest.approx(fine_basis[::-1])
    assert study.recommended_h == 0.25


def test_order_from_finest_three_applies_to_every_pair():
    # A fourth level outside the quadratic trend must not change the order.
    study = mesh_independence([2, 1, 6, 4], [-104, -101, -140, -116], target_gci_pct=5)
    assert study.p == pytest.approx(2)
    assert study.f_ext == pytest.approx(-100)
    assert study.gci_pct == pytest.approx([125 / 101, 500 / 104, 2400 / 116])
    assert study.recommended_h == 2


def test_unequal_refinement_and_no_passing_mesh():
    h = [0.2, 0.25, 0.5]
    study = mesh_independence(h, [1 + x**1.7 for x in h], target_gci_pct=0.1)
    assert study.p == pytest.approx(1.7)
    assert study.f_ext == pytest.approx(1)
    assert study.recommended_h is None


def test_inclusive_limit_and_no_unverified_coarsest_mesh():
    study = mesh_independence([1, 2, 4], [125, 126, 128], target_gci_pct=1)
    assert study.recommended_h == 1
    study = mesh_independence([1, 2, 4], [125, 126, 128], target_gci_pct=10)
    assert study.recommended_h == 2


@pytest.mark.parametrize(
    "values, target, expected",
    [([100, 101, 101.2, 104.25], 2.0, 1), ([-0.01, 0.99, 1.19, 4.24], 110, None)],
)
def test_recommendation_stops_at_first_failing_mesh(values, target, expected):
    study = mesh_independence([1, 2, 2.2, 8.8], values, target_gci_pct=target)
    assert study.gci_pct[2] < target < study.gci_pct[1]
    assert study.recommended_h == expected


@pytest.mark.parametrize(
    "h, f",
    [
        ([1, 2], [1, 2]),
        ([1, 2, 4], [1, 2]),
        ([0, 2, 4], [1, 2, 4]),
        ([1, 2, 2], [1, 2, 4]),
        ([1, 2, 4, 4.1], [1, 2, 4, 5]),
        ([1, 2, math.inf], [1, 2, 4]),
        ([1, 2, 4], [1, math.nan, 4]),
        ([1, 2, 4], [0, 1, 4]),
        ([1, 2, 4], [1, 1, 4]),
        ([1, 2, 4], [1, 3, 4]),
        ([1, 2, 4], [1, 2, 1]),
        ([1, 2, 4, 8], [1, 2, 4, 3]),
    ],
)
def test_invalid_or_nonconvergent_study(h, f):
    with pytest.raises(ValueError):
        mesh_independence(h, f, target_gci_pct=1)


@pytest.mark.parametrize("target", [0, -1, math.inf, math.nan])
def test_invalid_target(target):
    with pytest.raises(ValueError):
        mesh_independence([1, 2, 4], [1, 2, 4], target_gci_pct=target)

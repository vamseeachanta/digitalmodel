"""Synthetic scalar checks for mesh-machine plan #5585, section 3, step 2.

Run with python -m pytest tests/solvers/fea/test_mesh_convergence.py
"""

from math import inf, nan

import pytest

from digitalmodel.fea.mesh_machine.convergence import (
    MeshLevel,
    Tolerance,
    assess_convergence,
)

# Illustrative project limits for this fixture.
STRESS = Tolerance(unit="MPa", scale=1, relative_pct=5, absolute=0.02)
LADDER = (
    MeshLevel(4, {"stress": 116}),
    MeshLevel(2, {"stress": 104}),
    MeshLevel(1, {"stress": 101}),
    MeshLevel(0.5, {"stress": 100.25}),
)


def test_three_mesh_fit_does_not_settle_two_changes():
    result = assess_convergence(LADDER[:3], {"stress": STRESS})
    assert result.status == "NOT_ESTABLISHED"
    assert result.stop_reason == "tolerance_exceeded"
    stress = result.quantities["stress"]
    fit = stress.estimate
    # q = 100 + h². log(12/3)/log(2) = 2, 101 + (101-104)/3 = 100.
    assert fit.h == (1, 2, 4)
    assert fit.p == pytest.approx(2)
    assert fit.f_ext == pytest.approx(100)
    # 100 * 1.25 * (3/101) / 3 = 1.2376%.
    assert fit.gci_fine_pct == pytest.approx(1.2376, abs=0.00005)
    first, second, third = stress.history
    assert first.change_pct is None
    # Step 2 quotes 12/116 on the coarse basis. Section 1 screens on
    # the new value throughout, giving 12/104 and 3/101.
    assert 100 * second.absolute_change / first.value == pytest.approx(
        10.3448, abs=0.00005
    )
    assert second.change_pct == pytest.approx(11.5385, abs=0.00005)
    assert third.change_pct == pytest.approx(2.9703, abs=0.00005)
    assert [row.within_tolerance for row in stress.history] == [None, False, True]


def test_fourth_mesh_meets_two_successive_five_percent_changes():
    result = assess_convergence(LADDER, {"stress": STRESS}, max_levels=4)
    assert result.status == "NUMERICALLY_CONVERGED"
    assert result.stop_reason == "two_successive_changes"
    stress = result.quantities["stress"]
    # 100 * 0.75 / 100.25 = 0.7481%. Finest correction = -0.75/3.
    assert stress.history[-1].change_pct == pytest.approx(0.7481, abs=0.00005)
    assert stress.estimate.f_ext == pytest.approx(100)
    assert stress.estimate.h == (0.5, 1, 2)


def test_every_quantity_needs_both_changes():
    levels = [
        MeshLevel(row.h_mm, {**row.values, "w": -row.values["stress"]})
        for row in LADDER
    ]
    limits = {"stress": STRESS, "w": Tolerance("mm", 1, 2, 0.01)}
    result = assess_convergence(levels, limits)
    assert result.status == "NOT_ESTABLISHED"
    assert result.quantities["stress"].reason == "converged"
    assert result.quantities["w"].reason == "tolerance_exceeded"
    assert result.quantities["w"].history[-2].change_pct == pytest.approx(300 / 101)


def test_zero_value_uses_scale_and_also_requires_absolute_limit():
    # Changes of 0.02 and 0.01 MPa give 2% and 1% on the 1 MPa scale.
    levels = [
        MeshLevel(4, {"q": 0.03}),
        MeshLevel(2, {"q": 0.01}),
        MeshLevel(1, {"q": 0}),
    ]
    result = assess_convergence(levels, {"q": STRESS})
    assert result.status == "NUMERICALLY_CONVERGED"
    assert result.quantities["q"].history[-1].change_pct == pytest.approx(1)
    assert result.quantities["q"].estimate is None
    strict = assess_convergence(levels, {"q": Tolerance("MPa", 1, 5, 0.01)})
    assert strict.status == "NOT_ESTABLISHED"
    assert strict.quantities["q"].history[1].within_tolerance is False


@pytest.mark.parametrize("scale", [0, -1, nan, inf])
def test_invalid_scale_rejected(scale):
    with pytest.raises(ValueError, match="scale"):
        Tolerance("MPa", scale, 5, 0.01)


@pytest.mark.parametrize(
    "middle, reason",
    [
        ({}, "missing_result"),
        ({"stress": None}, "missing_result"),
        ({"stress": nan}, "nonfinite_result"),
        ({"stress": inf}, "nonfinite_result"),
    ],
)
def test_invalid_attempt_is_retained_without_bridging_gap(middle, reason):
    levels = [LADDER[0], MeshLevel(3, middle), *LADDER[1:]]
    result = assess_convergence(levels, {"stress": STRESS})
    assert result.status == "NOT_ESTABLISHED"
    stress = result.quantities["stress"]
    assert result.stop_reason == stress.reason == reason
    assert stress.estimate is None
    assert [row.h_mm for row in stress.history] == [4, 3, 2, 1, 0.5]
    assert stress.history[1].value is None
    assert stress.history[2].change_pct is None


@pytest.mark.parametrize(
    "values, diagnostic",
    [
        ([102, 100, 101], "oscillation"),
        ([102, 101, 101], "stagnation"),
        ([103, 102, 100], "divergence"),
        ([103, 104, 101, 100.25], "oscillation"),
    ],
)
def test_small_changes_do_not_hide_invalid_sequences(values, diagnostic):
    levels = [MeshLevel(row.h_mm, {"q": value}) for row, value in zip(LADDER, values)]
    result = assess_convergence(levels, {"q": STRESS})
    assert result.status == "NOT_ESTABLISHED"
    assert diagnostic in result.stop_reason
    assert result.quantities["q"].estimate is None


def test_insufficient_levels_and_budget_stops():
    limits = {"stress": STRESS}
    assert assess_convergence(LADDER[:2], limits).stop_reason == "insufficient_levels"
    for result in (
        assess_convergence(LADDER[:3], limits, max_levels=3),
        assess_convergence(LADDER, limits, max_levels=3),
        assess_convergence(LADDER, limits, budget_exhausted=True),
    ):
        assert result.status == "NOT_ESTABLISHED"
        assert result.stop_reason == "budget_exhausted"


@pytest.mark.parametrize("size", [nan, inf, 0, -1, 4, 5])
def test_sizes_must_refine_in_attempt_order(size):
    with pytest.raises(ValueError, match="mesh sizes"):
        assess_convergence(
            [LADDER[0], MeshLevel(size, {"stress": 104})], {"stress": STRESS}
        )


def test_change_limit_is_inclusive():
    # 5/100 meets 5% exactly, followed by 1/99.
    levels = [
        MeshLevel(4, {"q": 105}),
        MeshLevel(2, {"q": 100}),
        MeshLevel(1, {"q": 99}),
    ]
    result = assess_convergence(levels, {"q": STRESS})
    assert result.quantities["q"].history[1].change_pct == 5
    assert result.status == "NUMERICALLY_CONVERGED"


def test_policy_must_declare_units_and_finite_positive_limits():
    with pytest.raises(ValueError, match="unit"):
        Tolerance("", 1, 5, 0.01)
    with pytest.raises(ValueError, match="relative_pct"):
        Tolerance("mm", 1, nan, 0.01)
    with pytest.raises(ValueError, match="absolute"):
        Tolerance("mm", 1, 5, 0)
    with pytest.raises(ValueError, match="quantity"):
        assess_convergence(LADDER, {})

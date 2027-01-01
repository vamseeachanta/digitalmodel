"""Twin comparison report: synthetic fixtures at each tolerance edge (#6800)."""

import math

import numpy as np
import pytest

from digitalmodel.structural.twin_comparison import (
    AGREEMENT,
    TOLERANCES,
    TwinCheck,
    TwinPlan,
    compare_twins,
)

# Tolerances from issue #6800, declared before any run (fractions).
ISSUE_TOLERANCES = {
    "reaction_sum": 0.001,
    "displacement": 0.02,
    "far_field_stress": 0.02,
    "linearised_stress": 0.03,
    "buckling_factor": 0.05,
    "closed_form_beam_shell": 0.05,
    "closed_form_plate_patch": 0.10,
}


def _plan(tolerance_class, column="calculix"):
    check = TwinCheck("q", "MPa", {column: tolerance_class})
    return TwinPlan("deck-pedestal", (check,))


def _row(tolerance_class, ratio, column="calculix", explanations=None):
    plan = _plan(tolerance_class, column)
    report = compare_twins(
        plan,
        plan.fingerprint,
        {"q": 100.0},
        {column: {"q": 100.0 * ratio}},
        explanations,
    )
    return report, report.rows[0]


def test_tolerances_match_issue():
    assert TOLERANCES == ISSUE_TOLERANCES
    assert AGREEMENT == 0.01


@pytest.mark.parametrize("tolerance_class, tol", sorted(ISSUE_TOLERANCES.items()))
def test_just_inside_and_just_outside_each_tolerance(tolerance_class, tol):
    _, inside = _row(tolerance_class, 1.0 + 0.99 * tol)
    _, outside = _row(tolerance_class, 1.0 - 1.01 * tol)
    assert inside.status in {"AGREE", "WITHIN TOLERANCE"}
    assert outside.status == "MISS"
    assert outside.relative_difference == pytest.approx(1.01 * tol)


def test_one_percent_band_is_agreement_but_never_widens_a_tighter_tolerance():
    assert _row("displacement", 1.0099)[1].status == "AGREE"
    assert _row("displacement", 1.015)[1].status == "WITHIN TOLERANCE"
    # 0.5 % agrees in the plain sense, but the reaction-sum limit is 0.1 %.
    assert _row("reaction_sum", 1.005)[1].status == "MISS"


def test_miss_is_a_finding_with_its_explanation():
    report, row = _row(
        "buckling_factor", 1.06, explanations={("q", "calculix"): "S4R vs S8R"}
    )
    assert report.status == "FAIL"
    assert report.findings == (("q", "calculix", "S4R vs S8R"),)
    _, unexplained = _row("buckling_factor", 1.06)
    assert unexplained.finding == "unexplained"


def test_missing_twin_value_is_not_compared_never_pass():
    plan = TwinPlan(
        "deck-pedestal",
        (
            TwinCheck(
                "q", "MPa", {"calculix": "displacement", "pynite": "displacement"}
            ),
        ),
    )
    report = compare_twins(plan, plan.fingerprint, {"q": 1.0}, {"calculix": {"q": 1.0}})
    assert [r.status for r in report.rows] == ["AGREE", "NOT COMPARED"]
    assert report.status == "NOT COMPARED"
    none_twin = compare_twins(
        plan,
        plan.fingerprint,
        {"q": 1.0},
        {"calculix": {"q": 1.0}, "pynite": {"q": None}},
    )
    assert none_twin.status == "NOT COMPARED"
    no_reference = compare_twins(plan, plan.fingerprint, {}, {"calculix": {"q": 1.0}})
    assert {r.status for r in no_reference.rows} == {"NOT COMPARED"}
    zero_reference = compare_twins(
        plan, plan.fingerprint, {"q": 0.0}, {"calculix": {"q": 0.0}}
    )
    assert zero_reference.rows[0].status == "NOT COMPARED"


def test_tolerances_cannot_change_after_declaration():
    plan = _plan("displacement")
    fingerprint = plan.fingerprint
    widened = _plan("closed_form_plate_patch")
    with pytest.raises(ValueError, match="fingerprint"):
        compare_twins(widened, fingerprint, {"q": 1.0}, {"calculix": {"q": 1.05}})
    with pytest.raises(ValueError, match="tolerance class"):
        _plan("my_own_10_percent")
    with pytest.raises(ValueError, match="not declared"):
        compare_twins(plan, fingerprint, {"q": 1.0}, {"ansys2": {"q": 1.0}})


@pytest.mark.parametrize(
    "bad", [math.nan, math.inf, True, np.bool_(True), "1.0", [1.0]]
)
def test_unusual_values_are_refused(bad):
    plan = _plan("displacement")
    with pytest.raises(ValueError):
        compare_twins(plan, plan.fingerprint, {"q": 1.0}, {"calculix": {"q": bad}})
    with pytest.raises(ValueError):
        compare_twins(plan, plan.fingerprint, {"q": bad}, {"calculix": {"q": 1.0}})


def test_numpy_scalars_are_accepted():
    plan = _plan("displacement")
    report = compare_twins(
        plan,
        plan.fingerprint,
        {"q": np.float64(2.0)},
        {"calculix": {"q": np.float32(2.0)}},
    )
    assert report.status == "PASS"


@pytest.mark.parametrize(
    "subpart, checks",
    [("", (TwinCheck("q", "MPa", {"c": "displacement"}),)), ("p", ()), (None, ())],
)
def test_empty_plan_is_refused(subpart, checks):
    with pytest.raises(ValueError):
        TwinPlan(subpart, checks)


@pytest.mark.parametrize(
    "reference, twins", [(None, {}), ({}, None), ({}, {"calculix": None})]
)
def test_non_mapping_inputs_are_refused(reference, twins):
    plan = _plan("displacement")
    with pytest.raises(ValueError):
        compare_twins(plan, plan.fingerprint, reference, twins)


@pytest.mark.parametrize("cls, ref, twin, status", [
    ("displacement", 1, 1.01, "AGREE"),
    ("displacement", 1, 1.02, "WITHIN TOLERANCE"),
    # The 5% upper limit is 1.37 * 1.05 = 1.4385 exactly (#6800).
    ("buckling_factor", 1.37, 1.4385000000000001, "MISS"),
])
def test_decimal_tolerance_boundaries(cls, ref, twin, status):
    plan = _plan(cls)
    report = compare_twins(plan, plan.fingerprint, {"q": ref}, {"calculix": {"q": twin}})
    assert report.rows[0].status == status
    assert report.status == ("FAIL" if status == "MISS" else "PASS")


def test_malformed_comparison_inputs():
    with pytest.raises(ValueError, match="checks"):
        TwinPlan("part", None)
    with pytest.raises(ValueError, match="tolerance"):
        _plan([])
    with pytest.raises(ValueError, match="explanations"):
        _row("displacement", 1.2, explanations="miss")


@pytest.mark.parametrize("twins", [
    {"calculix": {"q": 1}, "extra": {}},
    {"calculix": {"q": np.timedelta64(1, "ns")}},
])
def test_twin_pass_requires_declared_columns_and_physical_values(twins):
    plan = _plan("displacement")
    # Equal numbers give zero difference only for a declared, numeric result.
    with pytest.raises(ValueError):
        compare_twins(plan, plan.fingerprint, {"q": 1}, twins)

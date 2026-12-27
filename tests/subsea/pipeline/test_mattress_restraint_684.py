"""Concrete-mattress restraint and spacing screen (aceengineer-website #684).

Check cases are the two rows printed in the issue: line 500 N/m submerged,
400 N/m horizontal, 200 N/m lift, line friction 0.5; mattress 50 kN submerged,
friction 0.5; safety factor 1.5. Hand check of row 2 (issue text):
400 - 0.5 x (500 - 200) = 250 N/m; 0.5 x (50 - 10) - 5 = 15 kN;
15 000 / (1.5 x 250) = 40.0 m.
"""

import math

import pytest

from digitalmodel.subsea.pipeline.mattress_restraint import mattress_restraint_spacing

LINE = dict(
    line_horizontal_load_n_per_m=400.0,
    line_lift_n_per_m=200.0,
    line_submerged_weight_n_per_m=500.0,
    line_friction_factor=0.5,
    mattress_submerged_weight_kn=50.0,
    mattress_friction_factor=0.5,
    safety_factor=1.5,
)


@pytest.mark.parametrize(
    "h_kn, lift_kn, restraint_kn, spacing_m",
    [(0.0, 0.0, 25.0, 25000.0 / 375.0), (5.0, 10.0, 15.0, 40.0)],
)
def test_issue_check_cases(h_kn, lift_kn, restraint_kn, spacing_m):
    r = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=h_kn, mattress_lift_kn=lift_kn
    )
    assert r["unrestrained_line_load_n_per_m"] == pytest.approx(250.0, rel=1e-12)
    assert r["mattress_restraint_kn"] == pytest.approx(restraint_kn, rel=1e-12)
    assert r["max_spacing_m"] == pytest.approx(spacing_m, rel=1e-12)
    assert round(r["max_spacing_m"], 1) == {25.0: 66.7, 15.0: 40.0}[restraint_kn]


def test_utilisation_at_given_spacing():
    r = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=5.0, mattress_lift_kn=10.0, spacing_m=30.0
    )
    # 1.5 x 250 N/m x 30 m / 15 000 N = 0.75
    assert r["utilisation"] == pytest.approx(0.75, rel=1e-12)
    assert r["status"] == "pass"
    over = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=5.0, mattress_lift_kn=10.0, spacing_m=50.0
    )
    assert over["utilisation"] == pytest.approx(1.25, rel=1e-12)
    assert over["status"] == "fail"


def test_mattress_own_margins():
    r = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=5.0, mattress_lift_kn=10.0
    )
    # sliding: 0.5 x (50 - 10) / 5 = 4.0; uplift: 50 / 10 = 5.0
    assert r["mattress_sliding_margin"] == pytest.approx(4.0, rel=1e-12)
    assert r["mattress_uplift_margin"] == pytest.approx(5.0, rel=1e-12)
    none = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0
    )
    assert none["mattress_sliding_margin"] is None
    assert none["mattress_uplift_margin"] is None


def test_line_lift_above_weight_leaves_no_friction():
    args = dict(LINE, line_lift_n_per_m=600.0)
    r = mattress_restraint_spacing(
        **args, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0
    )
    assert r["line_friction_n_per_m"] == 0.0
    assert r["unrestrained_line_load_n_per_m"] == pytest.approx(400.0)
    assert any("lift" in w and "no friction" in w for w in r["warnings"])


def test_line_held_by_own_friction_needs_no_mattress():
    args = dict(LINE, line_horizontal_load_n_per_m=100.0)
    r = mattress_restraint_spacing(
        **args, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0, spacing_m=20.0
    )
    assert r["unrestrained_line_load_n_per_m"] == 0.0
    assert r["max_spacing_m"] is None
    assert r["utilisation"] == 0.0
    assert r["status"] == "pass"


def test_mattress_that_slides_gives_no_restraint():
    r = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=30.0, mattress_lift_kn=0.0, spacing_m=10.0
    )
    assert r["mattress_restraint_kn"] == pytest.approx(-5.0)
    assert r["max_spacing_m"] is None
    assert r["status"] == "fail"
    assert r["mattress_sliding_margin"] == pytest.approx(25.0 / 30.0)


def test_cable_note_and_scope_warnings():
    r = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0, line_type="cable"
    )
    joined = " ".join(r["warnings"])
    assert "tension" in joined and "bend radius" in joined
    assert "bending" in joined and "scour" in joined


@pytest.mark.parametrize(
    "bad",
    [
        {"safety_factor": 0.0},
        {"line_friction_factor": -0.1},
        {"mattress_submerged_weight_kn": 0.0},
        {"line_submerged_weight_n_per_m": math.nan},
        {"line_horizontal_load_n_per_m": -1.0},
    ],
)
def test_invalid_inputs_refused(bad):
    with pytest.raises(ValueError):
        mattress_restraint_spacing(
            **dict(LINE, **bad), mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0
        )


def test_spacing_must_be_positive():
    with pytest.raises(ValueError):
        mattress_restraint_spacing(
            **LINE, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0, spacing_m=0.0
        )

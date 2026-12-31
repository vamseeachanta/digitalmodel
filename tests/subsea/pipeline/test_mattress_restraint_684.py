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


@pytest.mark.parametrize("spacing", [20.0, None])
def test_line_at_friction_limit_cannot_clear_an_unstable_mattress(spacing):
    # #9036: line friction = 0.5 x (500 - 200) = 150 N/m, leaving no line load.
    # The mattress still needs 30 kN against 0.5 x 50 = 25 kN available.
    args = dict(LINE, line_horizontal_load_n_per_m=150.0, spacing_m=spacing)
    r = mattress_restraint_spacing(**args, mattress_horizontal_load_kn=30, mattress_lift_kn=0)
    assert r["unrestrained_line_load_n_per_m"] == 0
    assert r["mattress_sliding_margin"] == pytest.approx(25 / 30)
    assert r["mattress_restraint_kn"] == -5
    assert r["status"] == "fail"
    assert r["utilisation"] is None
    lifted = mattress_restraint_spacing(**args, mattress_horizontal_load_kn=0, mattress_lift_kn=60)
    assert lifted["status"] == "fail"
    balanced = mattress_restraint_spacing(**args, mattress_horizontal_load_kn=25, mattress_lift_kn=0)
    assert balanced["status"] == "pass"


def test_method_bounds_contact_and_residual_loads():
    # #9036: no contact friction on either surface under net uplift.
    r = mattress_restraint_spacing(100, 750, 500, 0.5, 50, 5, 60, 0.5, 1.5, 20)
    assert r["unrestrained_line_load_n_per_m"] == 100
    assert r["mattress_restraint_kn"] == -5
    assert "q = max(H_l - mu_l max(W_l - L_l, 0), 0)" in r["method"]
    assert "R = mu_m max(W_m - L_m, 0) - H_m" in r["method"]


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


# Line lift above its submerged weight: the net uplift (L_l - W_l) over the
# spacing s is held down by the mattress and lowers its normal force
# (aceengineer-website #684, follow-up of 27 Dec 2026 to digitalmodel #9036).
UPLIFT = dict(LINE, line_lift_n_per_m=2500.0)


def test_transferred_line_uplift_fails_the_follow_up_example():
    # Follow-up example: line 500 N/m weight, 2500 N/m lift, 50 kN mattress,
    # 40 m spacing put 2000 N/m x 40 m = 80 kN of net uplift on the mattress,
    # more than its 50 kN weight: N = 50 - 80 = -30 kN, the mattress lifts off.
    r = mattress_restraint_spacing(
        **UPLIFT, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0, spacing_m=40.0
    )
    assert r["transferred_line_uplift_n_per_m"] == pytest.approx(2000.0, rel=1e-12)
    assert r["mattress_normal_force_kn"] == pytest.approx(-30.0, rel=1e-12)
    assert r["uplift_spacing_limit_m"] == pytest.approx(25.0, rel=1e-12)
    assert r["status"] == "fail"
    assert r["utilisation"] > 1.0
    assert any("transferred" in w for w in r["warnings"])


def test_transferred_line_uplift_spacing_limit_by_hand():
    # q = 400 N/m (no line friction); R0 = 0.5 x 50 = 25 kN.
    # mu_m (W_m - u s) = SF q s  ->  s = 25 000 / (1.5 x 400 + 0.5 x 2000) = 15.625 m.
    r = mattress_restraint_spacing(
        **UPLIFT, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0
    )
    assert r["max_spacing_m"] == pytest.approx(15.625, rel=1e-12)
    # At 15.625 m: friction 0.5 x (50 - 31.25) = 9.375 kN = 1.5 x 400 x 15.625 N.
    at = mattress_restraint_spacing(
        **UPLIFT, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0, spacing_m=15.625
    )
    assert at["mattress_normal_force_kn"] == pytest.approx(18.75, rel=1e-12)
    assert at["utilisation"] == pytest.approx(1.0, rel=1e-12)
    # 40 m against 15.625 m: 2.56.
    over = mattress_restraint_spacing(
        **UPLIFT, mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0, spacing_m=40.0
    )
    assert over["utilisation"] == pytest.approx(2.56, rel=1e-12)


def test_no_transferred_uplift_when_line_lift_below_weight():
    r = mattress_restraint_spacing(
        **LINE, mattress_horizontal_load_kn=5.0, mattress_lift_kn=10.0, spacing_m=30.0
    )
    assert r["transferred_line_uplift_n_per_m"] == 0.0
    assert r["mattress_normal_force_kn"] == pytest.approx(40.0, rel=1e-12)
    assert r["uplift_spacing_limit_m"] is None
    assert r["max_spacing_m"] == pytest.approx(40.0, rel=1e-12)


def test_line_uplift_without_horizontal_load_still_checks_mattress_sliding():
    # Codex review of aceengineer-website #686: H_l = 0 leaves q = 0, but the line's
    # net uplift p = 2500 - 500 = 2000 N/m still loads each mattress. At 24 m:
    # N = 50 - 2.0 x 24 = 2 kN; friction 0.5 x 2 = 1 kN < its own 5 kN: it slides.
    # Limit mu_m (W_m - p s) - H_m = 0  ->  s = (25 - 5) x 1000 / (0.5 x 2000) = 20 m.
    args = dict(LINE, line_horizontal_load_n_per_m=0.0, line_lift_n_per_m=2500.0,
                mattress_horizontal_load_kn=5.0, mattress_lift_kn=0.0)
    r = mattress_restraint_spacing(**args, spacing_m=24.0)
    assert r["unrestrained_line_load_n_per_m"] == 0.0
    assert r["mattress_normal_force_kn"] == pytest.approx(2.0, rel=1e-12)
    assert r["max_spacing_m"] == pytest.approx(20.0, rel=1e-12)
    assert r["utilisation"] == pytest.approx(1.2, rel=1e-12)
    assert r["status"] == "fail"
    assert not any("no mattress is needed" in w for w in r["warnings"])
    ok = mattress_restraint_spacing(**args, spacing_m=16.0)
    assert ok["utilisation"] == pytest.approx(0.8, rel=1e-12)
    assert ok["status"] == "pass"


def test_no_line_load_and_no_uplift_needs_no_mattress():
    r = mattress_restraint_spacing(
        **dict(LINE, line_horizontal_load_n_per_m=100.0),
        mattress_horizontal_load_kn=0.0, mattress_lift_kn=0.0, spacing_m=30.0,
    )
    assert r["max_spacing_m"] is None
    assert r["utilisation"] == 0.0
    assert r["status"] == "pass"


def test_uplift_only_with_zero_mattress_friction_is_governed_by_lift_off():
    # Codex review of #9043: no horizontal load on line or mattress and mu_m = 0
    # leaves no sliding demand; only the 2000 N/m net uplift loads the mattress.
    # Lift-off at (50 - 0) x 1000 / 2000 = 25 m; at 10 m N = 50 - 20 = 30 kN.
    args = dict(LINE, line_horizontal_load_n_per_m=0.0, line_lift_n_per_m=2500.0,
                mattress_friction_factor=0.0, mattress_horizontal_load_kn=0.0,
                mattress_lift_kn=0.0)
    r = mattress_restraint_spacing(**args, spacing_m=10.0)
    assert r["mattress_normal_force_kn"] == pytest.approx(30.0, rel=1e-12)
    assert r["max_spacing_m"] == pytest.approx(25.0, rel=1e-12)
    assert r["utilisation"] == pytest.approx(0.4, rel=1e-12)
    assert r["status"] == "pass"
    over = mattress_restraint_spacing(**args, spacing_m=30.0)
    assert over["status"] == "fail"
    # With its own horizontal load and no friction the mattress still slides.
    slides = mattress_restraint_spacing(**dict(args, mattress_horizontal_load_kn=1.0), spacing_m=10.0)
    assert slides["status"] == "fail"

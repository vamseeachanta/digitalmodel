"""Tests for S-lay bending strain and the check of API RP 1111 (2009) Section 4.3.2.2.

Strain benchmark: 12.75" OD (0.32385 m). Check benchmark: X65, 0.508 m by
0.0127 m (D/t = 40), 300 m of water, 0.5 % ovality, safety factor 2.
"""
import pytest

from digitalmodel.subsea.pipeline.api_rp_1111_installation import (
    slay_sagbend_bending_strain,
    slay_overbend_bending_strain,
    slay_allowable_bending_strain,
    slay_bending_check,
)

# Benchmark pipe: 12.75" OD
_D = 12.75 * 0.0254  # 0.32385 m


def test_slay_sagbend_bending_strain_large_radius():
    """R_sagbend=200 m -> eps = 0.32385 / 400 = 0.000810."""
    eps = slay_sagbend_bending_strain(_D, R_sagbend=200.0)
    assert eps == pytest.approx(0.000810, rel=1e-2)


def test_slay_sagbend_bending_strain_small_radius():
    """R_sagbend=50 m -> eps = 0.32385 / 100 = 0.003239."""
    eps = slay_sagbend_bending_strain(_D, R_sagbend=50.0)
    assert eps == pytest.approx(0.003239, rel=1e-2)


def test_slay_overbend_bending_strain():
    """R_overbend=150 m -> eps = 0.32385 / 300 = 0.001080."""
    eps = slay_overbend_bending_strain(_D, R_overbend=150.0)
    assert eps == pytest.approx(0.001080, rel=1e-2)


# Hand calculation, X65 with D/t = 40:
#   epsilon_b = 1 / 80 = 0.0125, P_y = 2 x 448.16 / 40 = 22.408 MPa,
#   P_e = 2 x 207000 / 40^3 / 0.91 = 7.10852 MPa, P_c = 6.77571 MPa,
#   P_o = 1025 x 9.81 x 300 = 3.016575 MPa, P_o / (0.7 P_c) = 0.63600,
#   g = 1 / 1.1 = 0.90909,
#   allowable = 0.0125 x (0.90909 - 0.63600) / 2 = 0.001707 (0.17 %).
_CHECK = dict(
    t=0.0127, SMYS=448.16, sagbend_depth=300.0, overbend_depth=0.0, ovality=0.005,
    manufacturing="seamless", strain_amplification=1.0, bending_safety_factor=2.0,
)


def test_allowable_strain_hand_value():
    limit = slay_allowable_bending_strain(
        0.508, 0.0127, 448.16, 3.016575, 0.005, "seamless", 2.0)
    assert limit["epsilon_b"] == pytest.approx(0.0125)
    assert limit["pressure_ratio"] == pytest.approx(0.6360, abs=1e-4)
    assert limit["allowable_strain"] == pytest.approx(0.001707, abs=1e-6)


def test_allowable_strain_round_pipe_and_errata_bound():
    """Round pipe gives 0.0125 x 0.36400 / 2 = 0.002275; far below the former 0.005.

    With f_c = f_o / g (May 2011 errata) the oval pipe gives
    0.0125 x 0.90909 x 0.36400 / 2 = 0.002068, so the printed factor is lower.
    """
    args = (0.508, 0.0127, 448.16, 3.016575)
    round_pipe = slay_allowable_bending_strain(*args, 0.0, "seamless", 2.0)["allowable_strain"]
    oval = slay_allowable_bending_strain(*args, 0.005, "seamless", 2.0)["allowable_strain"]
    assert round_pipe == pytest.approx(0.002275, abs=1e-6)
    assert oval < round_pipe / 1.1 == pytest.approx(0.002068, abs=1e-6)


def test_allowable_matches_annex_d_table_d4():
    """Annex D, Table D.4: 8.625 in by 0.875 in, 12.2589 MPa, limit strain 0.0368."""
    limit = slay_allowable_bending_strain(
        0.219075, 0.022225, 482.633, 12.2589, 0.005, "seamless", 1.0)
    assert limit["allowable_strain"] == pytest.approx(0.0368, abs=1e-4)


def test_strains_without_check_inputs_have_no_verdict():
    res = slay_bending_check(D=_D, R_sagbend=200.0, R_overbend=150.0)
    assert res == {
        "pass": None,
        "sagbend_strain": pytest.approx(0.000809625),
        "overbend_strain": pytest.approx(0.0010795),
    }


def test_strain_between_old_and_new_limit_now_fails():
    """0.508 / (2 x 100) = 0.00254: passed at 0.5 %, above 0.001707 from the clause."""
    res = slay_bending_check(0.508, 100.0, 150.0, **_CHECK)
    assert res["pass"] is False
    assert res["sagbend_strain"] == pytest.approx(0.00254)
    assert res["sagbend_allowable_strain"] == pytest.approx(0.001707, abs=1e-6)
    # (2 x 0.00254 / 0.0125 + 0.6360) x 1.1 = 1.1467
    assert res["sagbend_utilization"] == pytest.approx(1.1467, abs=1e-4)
    # Overbend above water: 2 x (0.508 / 300) / 0.0125 x 1.1 = 0.29803
    assert res["overbend_utilization"] == pytest.approx(0.29803, abs=1e-5)
    assert res["overbend_allowable_strain"] == pytest.approx(0.0125 / 1.1 / 2)


def test_verdict_changes_at_the_allowable_strain():
    allow = slay_bending_check(0.508, 500.0, 500.0, **_CHECK)["sagbend_allowable_strain"]
    at_limit = 0.508 / (2 * allow)
    assert slay_bending_check(0.508, at_limit, 500.0, **_CHECK)["pass"] is True
    assert slay_bending_check(0.508, 0.999 * at_limit, 500.0, **_CHECK)["pass"] is False


def test_strain_amplification_is_applied():
    res = slay_bending_check(0.508, 200.0, 150.0, **{**_CHECK, "strain_amplification": 1.5})
    # (2 x 1.5 x 0.00127 / 0.0125 + 0.6360) x 1.1 = 1.0349; passes at 0.9231 without it
    assert res["sagbend_utilization"] == pytest.approx(1.0349, abs=1e-4)
    assert slay_bending_check(0.508, 200.0, 150.0, **_CHECK)["pass"] is True


def test_pressure_beyond_the_limit_leaves_no_strain():
    res = slay_bending_check(0.508, 5000.0, 5000.0, **{**_CHECK, "sagbend_depth": 600.0})
    assert res["sagbend_allowable_strain"] == 0.0
    assert res["pass"] is False


@pytest.mark.parametrize("change, message", [
    ({"ovality": None}, "ovality"),
    ({"bending_safety_factor": None}, "bending_safety_factor"),
    ({"t": 0.010}, "D/t"),
    ({"bending_safety_factor": 0.9}, "bending_safety_factor"),
    ({"strain_amplification": 0.9}, "strain_amplification"),
    ({"sagbend_depth": float("nan")}, "sagbend_depth"),
    ({"manufacturing": "forged"}, "manufacturing"),
])
def test_incomplete_or_invalid_check_inputs_raise(change, message):
    with pytest.raises(ValueError, match=message):
        slay_bending_check(0.508, 200.0, 150.0, **{**_CHECK, **change})


def test_slay_sagbend_invalid_radius():
    """R_sagbend <= 0 raises ValueError."""
    with pytest.raises(ValueError, match="R_sagbend must be positive"):
        slay_sagbend_bending_strain(_D, R_sagbend=0.0)
    with pytest.raises(ValueError, match="R_sagbend must be positive"):
        slay_sagbend_bending_strain(_D, R_sagbend=-10.0)


# Fail-open audit 2026-12-22: a NaN radius made the region utilisation NaN,
# max(0.0, nan) kept 0.0 and the check reported a PASS.
@pytest.mark.parametrize("radii", [
    (float("nan"), 150.0), (200.0, float("nan")), (float("nan"), float("nan")),
    (float("inf"), 150.0), (200.0, float("inf")),
])
def test_non_finite_radius_is_refused_not_passed(radii):
    with pytest.raises(ValueError, match="must be positive and finite"):
        slay_bending_check(0.508, *radii, **_CHECK)
    with pytest.raises(ValueError, match="must be positive and finite"):
        slay_bending_check(0.508, *radii)


@pytest.mark.parametrize("name", [
    "t", "SMYS", "sagbend_depth", "overbend_depth", "ovality",
    "strain_amplification", "bending_safety_factor",
])
def test_bool_check_input_is_refused(name):
    with pytest.raises(TypeError, match=name):
        slay_bending_check(0.508, 200.0, 150.0, **{**_CHECK, name: True})


def test_bool_radius_is_refused():
    with pytest.raises(TypeError, match="R_sagbend"):
        slay_bending_check(0.508, True, 150.0, **_CHECK)

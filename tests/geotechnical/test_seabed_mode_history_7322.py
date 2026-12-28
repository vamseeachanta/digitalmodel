"""Mode switching over a penetration history of the seabed model (#7322).

Randolph and Quiggin (2009), OMAE2009-79259, "Penetration Modes" and Figure 1,
pp. 2-3 (public copy at www.orcina.com/wp-content/uploads/OMAE2009-79259.pdf):

- the history starts as the static analysis does: Initial Penetration if the
  penetration is positive, Not In Contact otherwise;
- Not In Contact changes to Initial Penetration the first time the
  penetration becomes positive;
- Initial Penetration changes to Uplift when the pipe starts to lift up;
- Uplift changes to Not In Contact when the penetration falls to zero and to
  Repenetration when the penetration starts to increase again;
- Repenetration changes to Uplift when the pipe starts to lift up again;
- after a break of contact, the next contact is Repenetration.

zmax is the largest ever penetration and zP=0 the largest penetration at
which suction has started during uplift (p. 2). The parameter set is the
paper's Table 1 (p. 6). Expected values are worked by hand from Eqs (1) to (9).
"""

import math

import numpy as np
import pytest
from scipy.optimize import brentq

from digitalmodel.geotechnical.seabed_nonlinear_soil import (
    SeabedSoilModelError,
    initial_penetration_resistance_kn_per_m,
    penetration_history_response,
    repenetration_resistance_kn_per_m,
    uplift_resistance_kn_per_m,
)

# Table 1, p. 6: D 0.35 m, su0 5 kPa, rho 1.5 kPa/m, a 6, b 0.25, Kmax 200,
# fsuc 0.6, lambda_suc 0.4, lambda_rep 0.2.
D = 0.35
SOIL = dict(contact_diameter_m=D, su_mudline_kpa=5.0, su_gradient_kpa_per_m=1.5,
            a=6.0, b=0.25)
MODEL = dict(SOIL, k_max=200.0, f_suc=0.6, lambda_suc=0.4, lambda_rep=0.2)


def _pu(z):
    # Eq (1) by hand: Nc = 6 (z/D)^0.25 for z/D >= 0.1; su = 5 + 1.5 z.
    return 6.0 * (z / D) ** 0.25 * (5.0 + 1.5 * z) * D


def _p_ip(z):
    # Eqs (3), (4): zeta = z Kmax / D.
    zeta = z * 200.0 / D
    return zeta / (1.0 + zeta) * _pu(z)


def _uplift_unbounded(z, z0, p0):
    # Eqs (5) to (7) by hand.
    pu_suc = -0.6 * _pu(z)
    span = p0 - pu_suc
    a_ul = span / _pu(z0)
    dzeta = (z0 - z) * 200.0 / D
    return p0 - dzeta / (a_ul + dzeta) * span


def _run(history):
    return penetration_history_response(penetrations_m=history, **MODEL)


def test_modes_follow_figure_1_through_break_and_second_contact():
    out = _run([-0.01, 0.20, 0.35, 0.25, 0.30, 0.10, 0.0, -0.02, 0.05, 0.05])
    assert out["mode"] == [
        "not_in_contact", "initial_penetration", "initial_penetration", "uplift",
        "repenetration", "uplift", "not_in_contact", "not_in_contact",
        "repenetration", "repenetration",
    ]
    assert out["resistance_kn_per_m"][0] == 0.0
    assert out["resistance_kn_per_m"][6] == 0.0
    assert out["resistance_kn_per_m"][7] == 0.0


def test_static_start_in_contact_is_initial_penetration_on_the_backbone():
    out = _run([0.35])
    assert out["mode"] == ["initial_penetration"]
    # zeta = 200, Pu(D) = 6 * 1 * 5.525 * 0.35 = 11.6025 kN/m, P = 200/201 Pu.
    assert out["resistance_kn_per_m"][0] == pytest.approx(200.0 / 201.0 * 11.6025, rel=1e-12)
    assert out["max_penetration_m"][0] == pytest.approx(0.35)


def test_first_uplift_hand_value_with_suction_start_located_in_the_step():
    out = _run([0.35, 0.30])
    p0 = _p_ip(0.35)
    # The unbounded uplift resistance crosses zero inside the step, so suction
    # starts there: zP=0 is that crossing, found here by an independent root solve.
    assert _uplift_unbounded(0.30, 0.35, p0) < 0.0
    z_p0 = brentq(lambda z: _uplift_unbounded(z, 0.35, p0), 0.30, 0.35, xtol=1e-14)
    assert out["suction_start_penetration_m"][1] == pytest.approx(z_p0, rel=1e-9)
    # Eqs (8), (9): Pmin = exp(min(0, (z - zP=0)/(lambda_suc zmax))) Pu-suc(z).
    p_min = math.exp(min(0.0, (0.30 - z_p0) / (0.4 * 0.35))) * (-0.6 * _pu(0.30))
    expected = max(_uplift_unbounded(0.30, 0.35, p0), p_min)
    assert out["mode"] == ["initial_penetration", "uplift"]
    assert out["resistance_kn_per_m"][1] == pytest.approx(expected, rel=1e-9)


def test_each_step_equals_the_mode_function_with_the_carried_state():
    history = [0.35, 0.30, 0.32, 0.36, 0.31]
    out = _run(history)
    r = out["resistance_kn_per_m"]
    z_p0 = out["suction_start_penetration_m"][1]
    up1 = uplift_resistance_kn_per_m(
        penetration_m=0.30, start_penetration_m=0.35, start_resistance_kn_per_m=r[0],
        max_penetration_m=0.35, suction_start_penetration_m=z_p0, k_max=200.0,
        f_suc=0.6, lambda_suc=0.4, **SOIL)
    assert r[1] == pytest.approx(up1["resistance_kn_per_m"], rel=1e-12)
    rp = dict(start_penetration_m=0.30, start_resistance_kn_per_m=r[1],
              uplift_start_penetration_m=0.35, max_penetration_m=0.35,
              suction_start_penetration_m=z_p0, k_max=200.0, lambda_suc=0.4,
              lambda_rep=0.2, **SOIL)
    assert r[2] == pytest.approx(
        repenetration_resistance_kn_per_m(penetration_m=0.32, **rp)["resistance_kn_per_m"],
        rel=1e-12)
    # The repenetration episode continues from (0.30, r[1]) past the old zmax.
    assert r[3] == pytest.approx(
        repenetration_resistance_kn_per_m(penetration_m=0.36, **rp)["resistance_kn_per_m"],
        rel=1e-12)
    assert out["max_penetration_m"][3] == pytest.approx(0.36)
    # Second uplift starts at (0.36, r[3]); zP=0 is the deeper of the two
    # suction starts.
    assert out["mode"][4] == "uplift"
    z_p0_4 = out["suction_start_penetration_m"][4]
    assert z_p0_4 >= z_p0
    up2 = uplift_resistance_kn_per_m(
        penetration_m=0.31, start_penetration_m=0.36, start_resistance_kn_per_m=r[3],
        max_penetration_m=0.36, suction_start_penetration_m=z_p0_4, k_max=200.0,
        f_suc=0.6, lambda_suc=0.4, **SOIL)
    assert r[4] == pytest.approx(up2["resistance_kn_per_m"], rel=1e-12)


def test_resistance_is_continuous_at_a_load_reversal():
    out = _run([0.35, 0.35 - 1e-9])
    assert out["resistance_kn_per_m"][1] == pytest.approx(_p_ip(0.35), rel=1e-6)


def test_equal_steps_hold_the_mode_and_the_resistance():
    out = _run([0.20, 0.35, 0.35])
    assert out["mode"][2] == "initial_penetration"
    assert out["resistance_kn_per_m"][2] == pytest.approx(
        initial_penetration_resistance_kn_per_m(penetration_m=0.35, k_max=200.0, **SOIL),
        rel=1e-12)


def test_repenetration_before_any_suction_is_not_established():
    # A small uplift that stays in positive resistance, then repenetration:
    # Eq (14) needs zP=0, which the paper defines only once suction has started.
    with pytest.raises(SeabedSoilModelError, match="not established"):
        _run([0.35, 0.3499, 0.35])


def test_state_arrays_have_the_history_shape():
    out = _run(np.array([0.0, 0.1, 0.2]))
    for key in ("penetration_m", "resistance_kn_per_m", "max_penetration_m",
                "suction_start_penetration_m"):
        assert out[key].shape == (3,)
    assert np.isnan(out["suction_start_penetration_m"]).all()
    assert "Figure 1" in out["reference"]


@pytest.mark.parametrize("history", [[], [0.1, float("nan")], [0.1, float("inf")],
                                     [True, 0.1], "0.1", None])
def test_bad_histories_refused(history):
    with pytest.raises(SeabedSoilModelError):
        _run(history)


def test_second_uplift_reaches_decay_bound_with_negative_a_ul():
    history = ([i / 10000 for i in range(350, 249, -1)] + [0.0251]
               + [i / 10000 for i in range(250, 0, -1)])
    out = _run(history)
    # Eqs (5)-(9) at 0.0026 m. A_UL = -0.001323527, denominator = 12.855819330.
    assert out["mode"][-26] == "uplift"
    assert out["resistance_kn_per_m"][-26] == pytest.approx(-0.131761496, abs=1e-9)


THIRD_UPLIFT = dict(contact_diameter_m=1.0, su_mudline_kpa=5.0, su_gradient_kpa_per_m=2.0,
                    a=6.0, b=0.25, k_max=150.0, f_suc=0.7, lambda_suc=0.6, lambda_rep=0.2)


def test_third_uplift_past_negative_a_ul_singularity_is_refused():
    # Second-reader history. The final uplift starts at P0 = -0.467275 kN/m.
    # At 0.00005 m: A_UL = -0.126923703, delta_zeta = 0.1275, sum 0.000576297,
    # so H_UL = 221.2 and Eq (5) gives +44.490574 kN/m, about 118 Pu(z) (0.377238).
    # A negative A_UL puts H_UL outside 0 to 1; above the suction bound that
    # branch is not established, so the step is refused.
    history = [0.028, 0.0126, 0.0127, 0.0008, 0.0009, 0.00005]
    with pytest.raises(SeabedSoilModelError, match="not established"):
        penetration_history_response(penetrations_m=history, **THIRD_UPLIFT)
    # One step earlier the same history is accepted.
    out = penetration_history_response(penetrations_m=history[:-1], **THIRD_UPLIFT)
    assert out["mode"][-1] == "repenetration"


def test_third_uplift_direct_call_refuses_the_spike():
    # Same state as the final step, given to the mode function directly.
    out = penetration_history_response(
        penetrations_m=[0.028, 0.0126, 0.0127, 0.0008, 0.0009], **THIRD_UPLIFT)
    p0 = float(out["resistance_kn_per_m"][-1])
    assert p0 == pytest.approx(-0.467275, abs=5e-7)
    kw = {k: v for k, v in THIRD_UPLIFT.items() if k != "lambda_rep"}
    with pytest.raises(SeabedSoilModelError, match="not established"):
        uplift_resistance_kn_per_m(
            penetration_m=0.00005, start_penetration_m=0.0009, start_resistance_kn_per_m=p0,
            max_penetration_m=float(out["max_penetration_m"][-1]),
            suction_start_penetration_m=float(out["suction_start_penetration_m"][-1]), **kw)


@pytest.mark.parametrize("end", [0.0, -0.01, 0.000001])
def test_deeper_suction_onset_survives_a_single_uplift_step(end):
    # Table 1, Eqs (5)-(7) give the deeper zero. Eqs (13)-(14) then cap re-entry.
    history = [0.035, 0.025, 0.050]
    out = _run([*history, end, 0.035])
    assert out["suction_start_penetration_m"][3] == pytest.approx(0.04594903, abs=5e-9)
    assert out["resistance_kn_per_m"][-1] == pytest.approx(2.691053, abs=5e-7)
    refined = _run([*history, 0.040, end, 0.035])
    assert out["resistance_kn_per_m"][-1] == pytest.approx(refined["resistance_kn_per_m"][-1])


def test_small_reversal_under_suction_reaches_the_decay_bound():
    # Table 1, Eqs (5)-(9). At 1 mm the denominator is 13.69719 despite A_UL < 0.
    out = _run([0.035, 0.025, 0.0251, 0.001])
    assert out["resistance_kn_per_m"][2:] == pytest.approx([-0.973012, -0.072855], abs=5e-7)

"""Report revision J, drilling_riser.response_correction, worked by hand (#7102).

Synthetic pairs lie exactly on a line, so the least-squares fit returns that line
and every corrected angle is hand arithmetic. The criteria (2 deg mean, 4 deg
maximum) are the literals the existing response-correction tests use; they are
caller inputs here, not values re-read from a standard.
"""

import math

import pytest

from digitalmodel.drilling_riser.envelope import EnvelopeCriteria
from digitalmodel.drilling_riser.response_correction import (
    VON_MISES_COVERAGE,
    correct_flexjoint_response,
    fit_flexjoint_models,
    flexjoint_utilisation,
)
from digitalmodel.drilling_riser.riser_response import RiserResponse

CRITERIA = EnvelopeCriteria(2.0, 4.0, 0.67)
PRED = [0.5, 0.75, 1.0, 1.25, 1.5, 1.75, 2.0, 2.25]  # 8 pairs, the minimum


def _response(upper_deg, lower_deg):
    return RiserResponse(
        z_m=[0.0, 1.0], deflection_m=[0.0, 0.0], bending_moment_nm=[0.0, 0.0],
        angle_lower_rad=math.radians(lower_deg), angle_upper_rad=math.radians(upper_deg))


def _models(upper_scale, upper_bias, lower_scale, lower_bias, n=len(PRED)):
    p = PRED[:n]
    return fit_flexjoint_models(
        measured_upper_deg=[upper_scale * x + upper_bias for x in p], predicted_upper_deg=p,
        measured_lower_deg=[lower_scale * x + lower_bias for x in p], predicted_lower_deg=p)


def test_fit_recovers_the_exact_line():
    m = _models(1.2, 0.1, 0.8, 0.0)
    assert m.upper.active and m.lower.active
    assert m.upper.scale == pytest.approx(1.2, abs=1e-12)
    assert m.upper.bias == pytest.approx(0.1, abs=1e-12)
    assert m.lower.scale == pytest.approx(0.8, abs=1e-12)
    assert m.lower.bias == pytest.approx(0.0, abs=1e-12)
    assert (m.upper.domain_lo, m.upper.domain_hi) == (0.5, 2.25)


def test_upward_correction_tightens_by_hand():
    # upper: 1.2 * 1.5 + 0.1 = 1.9 deg; lower: 0.8 * 1.0 = 0.8 deg (sign dropped)
    cf = correct_flexjoint_response(_response(1.5, -1.0), _models(1.2, 0.1, 0.8, 0.0))
    assert cf.raw_static_angle_deg == pytest.approx(1.5, rel=1e-12)
    assert cf.corrected_static_angle_deg == pytest.approx(1.9, rel=1e-12)
    assert cf.decision_static_angle_deg == pytest.approx(1.9, rel=1e-12)
    assert cf.status == "active" and not cf.escalated
    assert cf.provenance["von_mises"] == VON_MISES_COVERAGE
    # U = max(1.9 / 2.0, (1.9 + 0.5) / 4.0) = max(0.95, 0.60) = 0.95
    u = flexjoint_utilisation(cf.decision_static_angle_deg, CRITERIA, dyn_angle_deg=0.5)
    assert u == pytest.approx(0.95, rel=1e-12)


def test_downward_correction_never_lowers_the_decision():
    # both joints 0.8 x: corrected max(1.2, 0.8) = 1.2 deg; decision keeps raw 1.5 deg
    cf = correct_flexjoint_response(_response(1.5, -1.0), _models(0.8, 0.0, 0.8, 0.0))
    assert cf.corrected_static_angle_deg == pytest.approx(1.2, rel=1e-12)
    assert cf.decision_static_angle_deg == pytest.approx(1.5, rel=1e-12)
    # U = max(1.5 / 2.0, (1.5 + 0.5) / 4.0) = 0.75
    u = flexjoint_utilisation(cf.decision_static_angle_deg, CRITERIA, dyn_angle_deg=0.5)
    assert u == pytest.approx(0.75, rel=1e-12)


def test_seven_pairs_escalate_to_raw_physics():
    cf = correct_flexjoint_response(_response(1.5, -1.0), _models(1.2, 0.1, 0.8, 0.0, n=7))
    assert cf.escalated and cf.status == "escalate"
    assert cf.corrected_static_angle_deg == pytest.approx(1.5, rel=1e-12)
    assert cf.decision_static_angle_deg == pytest.approx(1.5, rel=1e-12)


def test_out_of_domain_angle_escalates():
    # 2.5 deg lies above the fitted domain [0.5, 2.25] deg
    cf = correct_flexjoint_response(_response(2.5, -1.0), _models(1.2, 0.1, 0.8, 0.0))
    assert cf.escalated
    assert cf.decision_static_angle_deg == pytest.approx(2.5, rel=1e-12)


@pytest.mark.parametrize("angle", [-1.0, 1.0])
def test_f20_signed_decision_angle_enters_as_magnitude(angle):
    # Before the fix -1 deg gave U = max(-1 / 2, -1 / 4) = -0.25, a GO.
    # Now U = max(1 / 2, 1 / 4) = 0.5 for either sign, as the envelope's abs().
    assert flexjoint_utilisation(angle, CRITERIA) == pytest.approx(0.5, rel=1e-12)


@pytest.mark.parametrize("limit", [0.0, -4.0, math.nan, math.inf])
def test_f21_bad_maximum_limit_override_is_refused(limit):
    # Before the fix 0 raised ZeroDivisionError and -4, NaN and inf were
    # silently dropped from the max().
    with pytest.raises(ValueError, match="fj_max_limit_deg"):
        flexjoint_utilisation(1.0, CRITERIA, fj_max_limit_deg=limit)


def test_maximum_limit_override_by_hand():
    # U = max(1.0 / 2.0, (1.0 + 1.0) / 2.5) = 0.8
    assert flexjoint_utilisation(1.0, CRITERIA, dyn_angle_deg=1.0, fj_max_limit_deg=2.5) == \
        pytest.approx(0.8, rel=1e-12)

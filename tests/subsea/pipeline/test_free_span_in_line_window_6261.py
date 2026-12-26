"""In-line span limit inside a failing window narrower than one search step (#6261).

DNV-RP-F105 (February 2006) Sec. 2.3.3, as the module states it:
    margin(L) = fn_IL(L) / gamma_IL - U gamma_on_IL / D x (1 - L / (250 D))
fn_IL = C1 / (2 pi L^2) sqrt(EI / m_e) falls with L and the demand falls to zero at
L = 250 D, so the margin is not monotone. With u = L / (250 D) and
B = U gamma_on_IL / D the margin is B (alpha / u^2 - (1 - u)) with
alpha = a / (gamma_IL B (250 D)^2) and a = C1 / (2 pi) sqrt(EI / m_e).
It just touches zero at alpha = 4/27, u = 2/3. Above that speed the screen fails
for u between the two roots in (0, 1) of u^3 - u^2 + alpha = 0.

Case: OD 0.3 m, wall 0.015 m, gap 0.45 m (e/D = 1.5, Ca = 1.0, Sec. 6.9.1), no
wave, gamma_CF = 1.0, every other input at the PipeSpanInput default.
Worked by hand (pinned-pinned, C1 = 9.87):
    EI = 207e9 x pi/64 x (0.3^4 - 0.27^4)                  = 2.830463e7 N m^2
    m_e = 7850 A_steel + 900 A_bore + 1025 x 1.0 x pi/4 D^2 = 229.4109 kg/m
    a = 9.87 / (2 pi) sqrt(EI / m_e)                        = 551.7712 m^2/s
    U_t = (a / 1.4) / (4/27 x 1.1 / 0.3 x 75^2)             = 0.1289855 m/s
At U = 1.00005 U_t, alpha = 0.1481407, the roots are u = 0.663941 and 0.669385,
so the screen fails from 49.796 m to 50.204 m: a window 0.82 % wide, narrower
than the 2 % step of the search. The in-line limit is 49.796 m and it governs over
the cross-flow limit of 56.64 m.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span.models import BoundaryConditionF105, PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import (
    CRITERION_IN_LINE,
    SpanAllowableLength,
)

OD, WT = 0.3, 0.015
C1 = {
    BoundaryConditionF105.PINNED_PINNED: 9.87,
    BoundaryConditionF105.FIXED_PINNED: 15.42,
    BoundaryConditionF105.FIXED_FIXED: 22.4,
}


def case(velocity, bc=BoundaryConditionF105.PINNED_PINNED):
    return PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=10.0, current_velocity_ms=velocity,
                         wave_velocity_ms=0.0, seabed_gap_m=0.45, gamma_CF=1.0, bc=bc)


def hand_constant(bc):
    """a = C1 / (2 pi) sqrt(EI / m_e), from the definitions."""
    inner = OD - 2 * WT
    ei = 207e9 * math.pi / 64 * (OD**4 - inner**4)
    mass = math.pi / 4 * (7850 * (OD**2 - inner**2) + 900 * inner**2 + 1025 * 1.0 * OD**2)
    return C1[bc] / (2 * math.pi) * math.sqrt(ei / mass)


def tangency_velocity(bc):
    return (hand_constant(bc) / 1.4) / (4 / 27 * 1.1 / OD * (250 * OD) ** 2)


def hand_window(velocity, bc):
    """Span lengths [m] between which the in-line margin is negative."""
    alpha = (hand_constant(bc) / 1.4) / (velocity * 1.1 / OD * (250 * OD) ** 2)
    roots = sorted(r.real for r in np.roots([1.0, -1.0, 0.0, alpha])
                   if abs(r.imag) < 1e-9 and 0.0 < r.real < 1.0)
    return roots[0] * 250 * OD, roots[1] * 250 * OD


def test_hand_values_of_the_issue_case():
    bc = BoundaryConditionF105.PINNED_PINNED
    assert hand_constant(bc) == pytest.approx(551.7712, abs=1e-4)
    assert tangency_velocity(bc) == pytest.approx(0.1289855, abs=1e-7)
    low, high = hand_window(1.00005 * tangency_velocity(bc), bc)
    assert low == pytest.approx(49.796, abs=5e-4)
    assert high == pytest.approx(50.204, abs=5e-4)
    assert (high - low) / low < 0.02


def test_issue_case_in_line_limit_governs():
    limits = SpanAllowableLength(case(0.12899191661252363), 0.0).limits()
    assert limits.in_line_m == pytest.approx(49.796, abs=5e-4)
    assert limits.cross_flow_m == pytest.approx(56.64, abs=5e-3)
    assert limits.allowable_m == limits.in_line_m
    assert limits.criterion == CRITERION_IN_LINE


@pytest.mark.parametrize("bc", list(C1))
@pytest.mark.parametrize("ratio", [1.000002, 1.00005, 1.000166, 1.000168, 1.01])
def test_in_line_limit_is_first_crossing(bc, ratio):
    velocity = ratio * tangency_velocity(bc)
    low, _ = hand_window(velocity, bc)
    assert SpanAllowableLength(case(velocity, bc), 0.0).limits().in_line_m == pytest.approx(low, rel=1e-6)


@pytest.mark.parametrize("bc", list(C1))
def test_no_window_below_tangency(bc):
    velocity = 0.99999 * tangency_velocity(bc)
    assert math.isinf(SpanAllowableLength(case(velocity, bc), 0.0).limits().in_line_m)

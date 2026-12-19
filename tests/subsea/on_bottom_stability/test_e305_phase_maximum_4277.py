"""E305 demand maximum between phase samples (#4277 item 45).

Audit case: D = 0.5 m, rho = 1000 kg/m3, wave amplitude 1 m/s, no current,
T = pi^2/2 s (omega = 4/pi), Cd = Cm = 1, Cl = 0, mu = 0.5, R = Fw = 1.
  drag    = 0.5 x 1000 x 1 x 0.5 x v|v|        = 250 cos|cos|
  inertia = 1000 x pi/4 x 0.25 x (-(4/pi) sin) = -250 sin
  demand  = |drag + inertia| / 0.5             = 500 |cos|cos| - sin|
Four samples (0, pi/2, pi, 3pi/2) all give 500 N/m. With cos > 0 the
derivative -cos(2 sin + 1) vanishes at sin = -1/2 (phase 11pi/6):
cos^2 - sin = 3/4 + 1/2 = 1.25, so the true maximum is 625 N/m > 550 N/m.
"""

import math

import pytest

from digitalmodel.subsea.on_bottom_stability.e305_simplified import Case, evaluate_case


def _case(phase_count):
    return Case(
        role="extreme_wave", wave_velocity_m_s=1.0, current_m_s=0.0,
        period_s=math.pi**2 / 2, R=1.0, Fw=1.0, cd=1.0, cm=1.0, cl=0.0, mu=0.5,
        target_safety_factor=1.0, gamma_st=1.0, reduction_application="wave_velocity",
        phase_rad=None, phase_count=phase_count,
    )


def _assess(phase_count):
    return evaluate_case(_case(phase_count), diameter_m=0.5, rho_water_kg_m3=1000.0,
                         available_weight_n_m=550.0)


def test_sampled_demand_at_the_audit_phases_is_500():
    for phase in (0.0, math.pi / 2, math.pi, 3 * math.pi / 2):
        value = Case(**{**_case(4).__dict__, "phase_rad": phase})
        result = evaluate_case(value, diameter_m=0.5, rho_water_kg_m3=1000.0,
                               available_weight_n_m=550.0)
        assert result.required_weight_n_m == pytest.approx(500.0, rel=1e-12)


@pytest.mark.parametrize("phase_count", [4, 7, 720])
def test_four_samples_no_longer_hide_the_625_peak(phase_count):
    result = _assess(phase_count)
    assert result.required_weight_n_m == pytest.approx(625.0, rel=1e-8)
    assert result.demand_pass is False
    assert math.sin(result.phase_rad) == pytest.approx(0.5 if math.cos(result.phase_rad) < 0 else -0.5, abs=1e-4)


def test_flat_maximum_is_found_without_refinement_explosion(monkeypatch):
    """PR #5074 review: T = pi^2/4 s gives a maximum flat to fourth order.

    omega = 8/pi, so inertia = -1000 x pi/4 x 0.25 x (8/pi) sin = -500 sin and
    demand = |250 cos|cos| - 500 sin| / 0.5. At phase
    3pi/2: |0 + 500| / 0.5 = 1000 N/m. With psi = phase - 3pi/2 > 0 the value
    is 1000 - O(psi^4), so a first-order bound cannot close the search.
    """
    from digitalmodel.subsea.on_bottom_stability import e305_simplified as module

    calls = {"n": 0}
    original = module._phase_demand

    def counted(*args):
        calls["n"] += 1
        return original(*args)

    monkeypatch.setattr(module, "_phase_demand", counted)
    value = Case(**{**_case(720).__dict__, "period_s": math.pi**2 / 4})
    result = evaluate_case(value, diameter_m=0.5, rho_water_kg_m3=1000.0,
                           available_weight_n_m=1000.0)
    assert result.unfactored_weight_n_m == pytest.approx(1000.0, rel=1e-9)
    assert calls["n"] < 20_000  # was more than 3,000,000 with the first-order bound

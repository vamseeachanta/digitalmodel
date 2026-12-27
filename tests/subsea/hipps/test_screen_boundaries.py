"""Boundary cases for valve closure, sizing and low-demand protection."""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.subsea.hipps.overpressure import overpressure_envelope
from digitalmodel.subsea.hipps.pressure_surge import simulate_surge
from digitalmodel.subsea.hipps.sil_analysis import classify_sil, pfd_avg_1oo1, pfd_avg_1oo2
from digitalmodel.subsea.hipps.valve_sizing import required_liquid_coefficient


def test_seating_on_round_trip():
    # Joukowsky rise at 2L/a is rho a v = 1 MPa for a complete stop.
    result = simulate_surge(
        length=880, diameter=0.2, density=1000, acoustic_speed=1000,
        initial_flow=0.01 * math.pi, reservoir_pressure=5e6, downstream_pressure=1e6,
        closure_time=1.76, duration=1.76, cells=20, characteristic="equal_percentage",
        rangeability=10,
    )
    assert result.valve_flow_m3_s[-1] == 0
    assert result.peak_pressure_pa == pytest.approx(6e6)


def test_integer_pressure_ramp():
    result = overpressure_envelope(*map(np.int16, [30000, 32000, 1000, 2, 1, 1]))
    assert result.p_at_close == 34000 and not result.passed


def test_sil_boundary_product():
    # Emerson D104215X012 p. 4. Exact lambda TI / 2 = 0.0001.
    result = classify_sil(pfd_avg_1oo1(2e-7, 1000), 4)
    assert result.sil == 3 and not result.meets_target


def test_liquid_factor_domain():
    # Fisher Control Valve Handbook §5.8.2. At FF=0.8, dp=0.64*(100-64).
    case = dict(rate=48, p_upstream=100, p_downstream=50, vapor_pressure=80,
                specific_gravity=1, unit_constant=1, piping_factor=1, recovery_factor=0.8)
    with pytest.raises(ValueError, match="critical_pressure_ratio"):
        required_liquid_coefficient(**case, critical_pressure_ratio=0.08)
    assert required_liquid_coefficient(**case, critical_pressure_ratio=0.8) == pytest.approx(10)


@pytest.mark.parametrize("target", [Decimal("2.7"), np.float32(2.7)])
def test_fractional_target(target):
    with pytest.raises(ValueError, match="whole SIL"):
        classify_sil(0.005, target)


def test_boolean_stroke():
    with pytest.raises(ValueError, match="t_close"):
        overpressure_envelope(95, 100, 2, False)
    assert overpressure_envelope(95, 100, 2, 3).p_at_close == 101


@pytest.mark.parametrize("approximation", [pfd_avg_1oo1, pfd_avg_1oo2])
def test_probability_domain(approximation):
    # x = 2.19. Both x/2 and x²/3 exceed unity.
    with pytest.raises(ValueError, match="PFD"):
        approximation(5e-5, 43800)

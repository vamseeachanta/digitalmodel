import pytest

from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator,
    SNCurveParameters,
)


@pytest.mark.parametrize(
    ("stress_range", "expected_cycles"),
    [(25.0, 32_000_000), (50.0, 1_000_000), (100.0, 125_000)],
)
def test_bilinear_cycle_threshold(stress_range, expected_cycles):
    # At SCF 2 the effective stresses are 50, 100 and 200 MPa.
    # Both power laws meet at 100 MPa and one million cycles.
    curve = SNCurveParameters(
        name="Synthetic", log_a1=12.0, m1=3.0,
        log_a2=16.0, m2=5.0, threshold=1e6,
    )
    calculator = FatigueDamageCalculator(curve, scf=2.0)
    assert calculator.cycles_to_failure(stress_range) == pytest.approx(expected_cycles)

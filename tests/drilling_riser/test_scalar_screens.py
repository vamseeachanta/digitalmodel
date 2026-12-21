"""Hand-worked scalar examples for assetutilities #347."""

import math

import pytest

from digitalmodel.drilling_riser import integrity, screening


def test_field_units():
    # Two feet of 5 lbf/ft, 12 lbf BOP, then signed segment weights.
    assert screening.dsouza_flex_riser_effective_weight(8, 3) == 5
    assert screening.gardner_bottom_tension(8, 3, 2, 12) == -2
    assert screening.gardner_top_tension(-2, [5, -1]) == 2
    assert screening.berner_riser_effective_tension(10, 2, 3, 1) == 5
    assert screening.miller_mud_column_pressure(10, 1000) == 520
    # Equal pressures cancel. The pressure difference of 1 psi on 1 in²
    # cancels the reference force of 1 lbf in the second example.
    assert screening.kim_natural_frequency_with_pressure(2, 5, 5, 1, 10, 20) == 2
    assert (
        screening.kim_natural_frequency_with_pressure(2, 1, 0, 1, 10, math.pi**2) == 0
    )
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        screening.kim_natural_frequency_with_pressure(2, 2, 0, 1, 10, math.pi**2)


def test_response_scaling():
    assert screening.grant_faired_drag_coefficient(1.2) == pytest.approx(0.84)
    assert screening.jacobsen_suppression_damage_ratio(0.8, 0.75) == 0.2
    assert screening.vandiver_lock_in_velocity(1, 2) == 10
    assert screening.imas_scr_response_amplification(2, 4, -2) == 1


def test_integrity():
    assert integrity.riser_effective_tension(10000, 200, 10) == 8000
    assert integrity.minimum_top_tension(200, 10, 1000, 1.25) == 3750
    # Zero Poisson ratio and t/D = 1/10 give 2E/1000.
    assert integrity.riser_collapse_pressure(200e9, 0.01, 0.1, 0) == pytest.approx(4e8)
    assert integrity.tensile_utilization(1e6, 0.01, 400e6) == 0.25
    assert integrity.bending_moment_from_offset(100, 0.5) == 50
    assert integrity.combined_loading_utilization(1, 4, 1, 2) == 0.75
    states = [dict(n_cycles=1, N_f=4), dict(n_cycles=5, N_f=10)]
    assert integrity.annual_fatigue_damage(states) == 0.75

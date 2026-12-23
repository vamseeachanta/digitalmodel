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
    # Equal pressures cancel.
    assert screening.kim_natural_frequency_with_pressure(2, 5, 5, 1, 10, 20) == 2
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        screening.kim_natural_frequency_with_pressure(2, 2, 0, 20, 1, G_FT)


G_FT = 9.80665 / 0.3048  # standard gravity, ft/s²


def test_kim_pressure_uses_string_tension():
    # f = 2 Hz, L = 1 ft, W = g lbf: T_0 = 4 f² L W / g = 16 lbf (#5895).
    kim = screening.kim_natural_frequency_with_pressure
    assert kim(2, 1, 0, 16, 1, G_FT) == pytest.approx(0, abs=1e-12)
    # 48 psi external on 1 in² adds 3 T_0: frequency doubles.
    assert kim(2, 0, 48, 1, 1, G_FT) == pytest.approx(4)


def test_kim_pressure_depends_on_length():
    # Same pressure load on a short and a long riser of equal weight (#5895).
    kim = screening.kim_natural_frequency_with_pressure
    assert kim(0.1, 100, 0, 100, 5000, 1e6) != pytest.approx(
        kim(0.1, 100, 0, 100, 50, 1e6)
    )


def test_kim_pressure_matches_taut_string():
    # Independent route: f = 1/(2L) sqrt(T g L / W) before and after delta_T.
    f_vac, length, weight = 0.1, 5000.0, 1e6
    tension = (2 * length * f_vac) ** 2 * weight / (G_FT * length)
    delta_t = (0 - 100) * 100.0
    f_p = math.sqrt((tension + delta_t) * G_FT * length / weight) / (2 * length)
    got = screening.kim_natural_frequency_with_pressure(
        f_vac, 100, 0, 100, length, weight
    )
    assert got == pytest.approx(f_p, rel=1e-12)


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

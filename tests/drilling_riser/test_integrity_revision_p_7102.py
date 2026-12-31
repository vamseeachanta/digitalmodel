"""Report revision P (#7102): integrity screens by hand, and fixes F39 to F41.

Hand values on synthetic SI inputs:

- collapse: 2 x 207e9 x (0.025 / 0.5)^3 / (1 - 0.3^2) = 51.75e6 / 0.91 Pa;
- tensile: 400 kN / (0.04 m2 x 500 MPa) = 0.02;
- combined: 400 / 1000 + 1000 / 4000 = 0.65;
- fatigue: 1e5 / 1e7 + 2e4 / 4e6 = 0.015 per year.
"""

import math

import pytest

from digitalmodel.drilling_riser import integrity as g


def test_collapse_pressure_by_hand():
    assert g.riser_collapse_pressure(207e9, 0.025, 0.5, 0.3) == pytest.approx(51.75e6 / 0.91, rel=1e-12)


def test_tensile_and_combined_utilisation_by_hand():
    assert g.tensile_utilization(400e3, 0.04, 500e6) == pytest.approx(0.02, rel=1e-12)
    assert g.combined_loading_utilization(400e3, 1000e3, 1000e3, 4000e3) == pytest.approx(0.65, rel=1e-12)


def test_annual_fatigue_damage_by_hand():
    states = [{"n_cycles": 1e5, "N_f": 1e7}, {"n_cycles": 2e4, "N_f": 4e6}]
    assert g.annual_fatigue_damage(states) == pytest.approx(0.015, rel=1e-12)
    assert g.annual_fatigue_damage([{"n_cycles": 1e5, "N_f": math.inf}]) == 0.0


def test_f39_collapse_overflow_is_refused():
    with pytest.raises(ValueError, match="not finite"):
        g.riser_collapse_pressure(1e308, 0.25, 0.5000001, 0.3)


@pytest.mark.parametrize("call", [
    lambda: g.tensile_utilization(1e308, 1e-308, 1e-10),
    lambda: g.combined_loading_utilization(1e308, 1e-300, 1.0, 1.0),
])
def test_f40_utilisation_overflow_raises_value_error(call):
    with pytest.raises(ValueError, match="not finite"):
        call()


@pytest.mark.parametrize("n_f", [True, "1e7", None])
def test_f41_cycles_to_failure_must_be_a_real_number(n_f):
    with pytest.raises(ValueError, match=r"sea_states\[0\]\['N_f'\]"):
        g.annual_fatigue_damage([{"n_cycles": 1e5, "N_f": n_f}])


def test_f41_missing_key_names_the_sea_state():
    with pytest.raises(ValueError, match=r"sea_states\[1\]"):
        g.annual_fatigue_damage([{"n_cycles": 1.0, "N_f": 10.0}, {"n_cycles": 1e5}])


def test_f41_damage_overflow_is_refused():
    with pytest.raises(ValueError, match="not finite"):
        g.annual_fatigue_damage([{"n_cycles": 1e300, "N_f": 1e-300}])

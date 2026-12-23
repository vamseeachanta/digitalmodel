"""Measured-strain fatigue damage per hour (issue #5831, step 3).

Synthetic strain histories with a hand-counted answer. DNV-RP-C203 (2011)
Table 2-1, curve D in air: log a1 = 12.164, m1 = 3 for N <= 1e7.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis.measured_damage import strain_damage_rate
from digitalmodel.subsea.viv_analysis.modal_reconstruction import reconstruct_strain

E_MPA = 207_000.0  # steel, synthetic case
RANGE_MPA = 100.0
CYCLES = 100
N_D_100 = 10 ** (12.164 - 3 * math.log10(RANGE_MPA))  # 1.459e6 cycles


def _alternating(cycles=CYCLES, stress_range=RANGE_MPA):
    """Turning points -a, +a, ..., -a: ``cycles`` full cycles of the given range."""
    amp = stress_range / 2.0 / E_MPA
    strain = amp * np.array([(-1.0) ** (i + 1) for i in range(2 * cycles + 1)])
    time_s = np.linspace(0.0, float(cycles), 2 * cycles + 1)  # 1 Hz
    return strain, time_s


def test_hand_count_damage_per_hour_curve_d():
    strain, time_s = _alternating()
    out = strain_damage_rate(strain, time_s, E_MPA, sn_curve="DNV-D")
    # 100 cycles of 100 MPa in 100 s: D = 100 / 1.459e6, per hour x 36.
    expected = CYCLES / N_D_100 * 3600.0 / CYCLES
    assert out.damage_per_hour[0] == pytest.approx(expected, rel=1e-9)
    assert out.damage_per_hour[0] == pytest.approx(2.4678e-3, rel=1e-4)
    assert out.fatigue_life_years[0] == pytest.approx(1.0 / (expected * 8766.0), rel=1e-9)
    assert out.duration_s == pytest.approx(100.0)
    assert out.governing_index == 0


def test_scf_multiplies_stress_once():
    strain, time_s = _alternating()
    base = strain_damage_rate(strain, time_s, E_MPA)
    doubled = strain_damage_rate(strain, time_s, E_MPA, scf=2.0)
    assert doubled.damage_per_hour[0] / base.damage_per_hour[0] == pytest.approx(8.0, rel=1e-9)


def test_rows_are_positions_and_governing_is_largest():
    strain, time_s = _alternating()
    grid = np.vstack([0.0 * strain, 0.5 * strain, strain])
    out = strain_damage_rate(grid, time_s, E_MPA)
    assert out.damage_per_hour[0] == 0.0
    assert math.isinf(out.fatigue_life_years[0])
    # 50 MPa is past the 1e7 knee: curve D second branch, log a2 = 15.606, m2 = 5.
    n_d_50 = 10 ** (15.606 - 5 * math.log10(50.0))  # 1.2915e7 cycles
    assert out.damage_per_hour[2] / out.damage_per_hour[1] == pytest.approx(n_d_50 / N_D_100, rel=1e-9)
    assert n_d_50 / N_D_100 == pytest.approx(8.853, rel=1e-3)
    assert out.governing_index == 2


def test_takes_reconstructed_strain_along_length():
    length, radius, modes = 100.0, 0.05, [1, 2, 3]
    time_s = np.linspace(0.0, 10.0, 401)
    q = np.outer([2e-3, 0.0, 0.0], np.sin(2 * np.pi * 1.0 * time_s))
    sensors = np.array([10.0, 30.0, 50.0, 70.0, 90.0])
    from digitalmodel.subsea.viv_analysis.modal_reconstruction import modal_curvature

    measured = radius * modal_curvature(sensors, length, modes) @ q
    rec = reconstruct_strain(sensors, measured, length, radius, modes, output_x=[25.0, 50.0])
    out = strain_damage_rate(rec.strain, time_s, E_MPA)
    assert out.governing_index == 1  # mode 1 antinode at mid-span
    assert np.all(out.damage_per_hour > 0.0)


def test_numpy_integer_inputs_match_float():
    strain, time_s = _alternating()
    ref = strain_damage_rate(strain, time_s, E_MPA)
    got = strain_damage_rate(strain, (time_s * 2).astype(np.int32), np.int32(207_000))
    # integer time doubled -> same counts over twice the duration
    assert got.damage_per_hour[0] == pytest.approx(ref.damage_per_hour[0] / 2.0, rel=1e-9)


@pytest.mark.parametrize("bad", ["nan_sample", "nan_row"])
def test_missing_strain_is_refused(bad):
    strain, time_s = _alternating()
    grid = np.vstack([strain, strain])
    if bad == "nan_sample":
        grid[0, 5] = np.nan
    else:
        grid[1, :] = np.nan  # a fully missing channel
    with pytest.raises(ValueError, match="finite"):
        strain_damage_rate(grid, time_s, E_MPA)


@pytest.mark.parametrize(
    "kwargs, match",
    [
        ({"time_s": [0.0, 1.0, 1.0]}, "increasing"),
        ({"time_s": [0.0, 1.0]}, "length"),
        ({"time_s": [0.0, np.nan, 2.0]}, "finite"),
        ({"youngs_modulus_mpa": 0.0}, "youngs_modulus_mpa"),
        ({"youngs_modulus_mpa": float("nan")}, "youngs_modulus_mpa"),
        ({"youngs_modulus_mpa": True}, "Boolean"),
        ({"scf": -1.0}, "scf"),
        ({"sn_curve": "DNV-Z"}, "S-N curve"),
        ({"strain": [[True, False, True]]}, "Boolean"),
        ({"strain": [1e-4, 2e-4, 1e-4j]}, "complex"),
    ],
)
def test_bad_inputs_are_refused(kwargs, match):
    args = {"strain": [1e-4, -1e-4, 1e-4], "time_s": [0.0, 1.0, 2.0], "youngs_modulus_mpa": E_MPA}
    args.update(kwargs)
    with pytest.raises(ValueError, match=match):
        strain_damage_rate(**args)

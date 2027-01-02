"""Hand checks for the nonlinear lumped-mass site column (#1185).

Stress rule with Gmax = 1 and reference strain 1 (tau_max = 1): loading to
strain 2 gives 2/(1+2) = 2/3. Reversal there: c = |-1 - 2/3| = 5/3, so strain 1
gives 2/3 - 1/(1 + 1/(5/3)) = 1/24 and strain 0 gives 2/3 - 2/(1 + 2/(5/3))
= -8/33. Reversal at (0, -8/33): c = 41/33, so strain 1 gives
-8/33 + 1/(1 + 33/41) = 761/2442 and strain 2 gives -8/33 + 2/(1 + 2*33/41)
= 1850/3531.
"""

import numpy as np
import pytest

from digitalmodel.seismic.nonlinear_site_response import (
    nonlinear_column,
    pyke_hyperbolic_stress,
)
from digitalmodel.seismic.site_response import propagate_outcrop_record

COLUMN = dict(thickness_m=[1.0] * 30, shear_wave_speed_m_s=[200.0] * 30 + [800.0],
              density_kg_m3=[1900.0] * 30 + [2400.0])


def pulse(samples=1500, step=0.005, peak=1.0):
    t = np.arange(samples) * step
    return peak * np.exp(-((t - 0.6) / 0.08) ** 2) * np.sin(2 * np.pi * 3.0 * (t - 0.6))


def test_pyke_stress_path_matches_hand_values():
    stress = pyke_hyperbolic_stress([0, 1, 2, 1, 0, 1, 2], shear_modulus_pa=1.0, reference_strain=1.0)
    expected = [0, 0.5, 2 / 3, 1 / 24, -8 / 33, 761 / 2442, 1850 / 3531]
    np.testing.assert_allclose(stress, expected, rtol=1e-12, atol=1e-15)


def test_pyke_stress_stays_below_the_strength():
    strain = 50 * np.sin(np.linspace(0, 20, 400)) * np.linspace(0, 1, 400)
    stress = pyke_hyperbolic_stress(strain, shear_modulus_pa=3.0, reference_strain=2.0)
    assert np.max(np.abs(stress)) < 6.0


@pytest.mark.parametrize("layers, step", [(30, 0.005), (60, 0.01)])
def test_small_strain_matches_the_linear_frequency_domain_column(layers, step):
    """60 layers, 8 substeps per sample: a stepwise outcrop acceleration misses by 10 %."""
    column = dict(thickness_m=[30.0 / layers] * layers, shear_wave_speed_m_s=[200.0] * layers + [800.0],
                  density_kg_m3=[1900.0] * layers + [2400.0])
    record = pulse(samples=round(7.5 / step), step=step)
    linear = propagate_outcrop_record(record, step, damping_ratio=[0.0] * (layers + 1), **column)
    result = nonlinear_column(record, step, reference_strain=[1e3] * layers,
                              max_substep_s=0.5 * (30.0 / layers) / 200.0, **column)
    surface = result["surface_acceleration_m_s2"]
    assert np.max(np.abs(surface - linear)) < 0.02 * np.max(np.abs(linear))
    assert np.max(np.abs(surface)) == pytest.approx(np.max(np.abs(linear)), rel=0.01)


def test_strong_motion_softens_and_caps_the_stress():
    record = pulse(peak=4.0)
    result = nonlinear_column(record, 0.005, reference_strain=[1e-4] * 30, **COLUMN)
    tau_max = 1900.0 * 200.0**2 * 1e-4
    assert np.max(np.abs(result["stress_pa"])) < tau_max
    linear = propagate_outcrop_record(record, 0.005, damping_ratio=[0.0] * 31, **COLUMN)
    assert np.max(np.abs(result["surface_acceleration_m_s2"])) < 0.8 * np.max(np.abs(linear))
    assert result["strain"].shape == (30, record.size)


def test_zero_record_and_int32_input():
    zero = nonlinear_column(np.zeros(50, dtype=np.int32), 0.01, reference_strain=[1e-3], thickness_m=[1.0],
                            shear_wave_speed_m_s=[200, 400], density_kg_m3=[np.int32(2000)] * 2)
    assert not zero["surface_acceleration_m_s2"].any() and not zero["stress_pa"].any()


@pytest.mark.parametrize("step, substeps", [(0.0025, 1), (0.001, 1), (0.01, 4), (0.1 * 0.1, 4), (0.0101, 5)])
def test_substeps_on_the_stability_edge(step, substeps):
    """h/vs = 1/200 = 0.005 s; the largest substep accepted is 0.0025 s."""
    result = nonlinear_column([0.0, 1.0, 0.0], step, reference_strain=[1e-3], thickness_m=[1.0],
                              shear_wave_speed_m_s=[200.0, 400.0], density_kg_m3=[2000.0] * 2,
                              max_substep_s=0.0025)
    assert result["substeps"] == substeps


@pytest.mark.parametrize("step, substeps", [(0.005, 256), (0.001, 52), (0.0025, 128)])
def test_default_substep_is_h_over_256_vs(step, substeps):
    """Limit 0.005/256 = 1.953125e-5 s: 0.005 s gives 256, 0.001 s gives 51.2 -> 52, 0.0025 s gives 128."""
    result = nonlinear_column([0.0, 1.0, 0.0], step, reference_strain=[1e-3], thickness_m=[1.0],
                              shear_wave_speed_m_s=[200.0, 400.0], density_kg_m3=[2000.0] * 2)
    assert result["substeps"] == substeps


def two_sine(duration_s=3.0, step=0.005, peak=2.0):
    t = np.arange(round(duration_s / step) + 1) * step
    a = (np.sin(2 * np.pi * 1.7 * t) + np.sin(2 * np.pi * 4.3 * t)) * np.sin(np.pi * t / t[-1]) ** 2
    return peak * a / np.max(np.abs(a))


def test_strong_motion_default_step_is_converged():
    """3 s two-sine record (1.7 and 4.3 Hz, 2 m/s2), reference strain 1e-3, 30 layers of 1 m.

    At the stability step 0.5*h/vs (2 substeps per 5 ms sample) the layer peak
    strains miss the converged ones by up to 67 % and PGA by 7 %. The default
    (256 substeps) agrees with half of it to 1 %.
    """
    record = two_sine()
    default = nonlinear_column(record, 0.005, reference_strain=[1e-3] * 30, **COLUMN)
    finer = nonlinear_column(record, 0.005, reference_strain=[1e-3] * 30, max_substep_s=0.005 / 512, **COLUMN)
    assert (default["substeps"], finer["substeps"]) == (256, 512)
    peak, peak_fine = (np.max(np.abs(r["strain"]), axis=1) for r in (default, finer))
    np.testing.assert_allclose(peak, peak_fine, rtol=0.01)
    pga, pga_fine = (np.max(np.abs(r["surface_acceleration_m_s2"])) for r in (default, finer))
    assert pga == pytest.approx(pga_fine, rel=0.01)


def test_substep_above_the_stability_step_is_refused():
    with pytest.raises(ValueError, match="at most"):
        nonlinear_column([0.0, 1.0], 0.01, max_substep_s=0.0026, **GOOD)


GOOD = dict(reference_strain=[1e-3], thickness_m=[1.0], shear_wave_speed_m_s=[200.0, 400.0],
            density_kg_m3=[2000.0, 2000.0])


@pytest.mark.parametrize("name, value", [
    ("acceleration_m_s2", [0.0, np.nan]), ("acceleration_m_s2", [True, False]),
    ("acceleration_m_s2", [1.0]), ("acceleration_m_s2", [1 + 1j, 0]),
    ("acceleration_m_s2", np.ma.masked_array([0.0, 1.0], mask=[0, 1])),
    ("acceleration_m_s2", ["0", "1"]), ("acceleration_m_s2", [None, 1.0]),
    ("time_step_s", 0.0), ("time_step_s", True), ("time_step_s", np.nan), ("time_step_s", None),
    ("reference_strain", [0.0]), ("reference_strain", []), ("reference_strain", [np.bool_(True)]),
    ("thickness_m", [1.0, 1.0]), ("shear_wave_speed_m_s", [200.0]),
    ("density_kg_m3", [2000.0, -1.0]), ("density_kg_m3", [np.datetime64("2020-01-01")] * 2),
    ("max_substep_s", 0.0), ("max_substep_s", True), ("max_substep_s", np.bool_(True)),
    ("max_substep_s", np.nan), ("max_substep_s", np.inf), ("max_substep_s", 1e-3 + 0j),
    ("max_substep_s", np.timedelta64(1, "ms")), ("max_substep_s", "1e-3"),
])
def test_bad_inputs_are_refused(name, value):
    kwargs = {"acceleration_m_s2": [0.0, 1.0], "time_step_s": 0.01, **GOOD, name: value}
    with pytest.raises((TypeError, ValueError)):
        nonlinear_column(**kwargs)


@pytest.mark.parametrize("name, value", [("shear_modulus_pa", 0.0), ("reference_strain", True),
                                         ("strain", [0.0, np.inf]), ("strain", [[0.0]]),
                                         ])
def test_pyke_bad_inputs_are_refused(name, value):
    kwargs = {"strain": [0.0, 1.0], "shear_modulus_pa": 1.0, "reference_strain": 1.0, name: value}
    with pytest.raises((TypeError, ValueError)):
        pyke_hyperbolic_stress(**kwargs)


def test_extreme_magnitudes_raise_value_error_without_warnings():
    """Overflowing stress, an underflowing h/vs and an overflowing outcrop sum."""
    import warnings
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(ValueError, match="floating-point"):
            pyke_hyperbolic_stress([0.0, 1e305], shear_modulus_pa=1e8, reference_strain=1e-3)
        with pytest.raises(ValueError, match="underflows"):
            nonlinear_column([0.0, 1.0], 0.01, reference_strain=[1e-3], thickness_m=[1e-300],
                             shear_wave_speed_m_s=[1e300, 1e300], density_kg_m3=[2000.0] * 2)
        with pytest.raises(ValueError, match="floating-point"):
            nonlinear_column([1e308, 1e308, 1e308], 0.01, max_substep_s=0.0025, **GOOD)

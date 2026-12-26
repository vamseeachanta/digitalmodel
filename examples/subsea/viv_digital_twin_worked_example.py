"""VIV digital twin worked example (#5831, step 4): measured against predicted damage.

SYNTHETIC record: no file of a measured dataset is used. The registry
(docs/domains/viv/measured-viv-datasets.yaml) names the one open dataset
(Glasgow 1412, CC BY 4.0); it is not downloaded, so reproduction of a public
test is not established here.

Chain: strain at seven sensors -> modal reconstruction (modes 1-3) -> strain
along the length -> rainflow and DNV-RP-C203 curve D (in air) -> damage per
hour, beside the screening prediction for the same current.

Inputs (synthetic): steel tube, pinned-pinned, L = 50 m, D = 0.5 m,
t = 0.02 m, E = 207 000 MPa. Current gives V_r = 6 for mode 1 (cross-flow
lock-in band [3, 16]). The "measured" response is mode 1 at A/D = 0.3 at the
screened natural frequency f_n; the prediction uses A/D = 0.4. Both stress
ranges lie on the m = 3 branch of curve D, so with no sensor noise the ratio of
measured to predicted damage per hour is (0.3 / 0.4)**3 = 27/64 = 0.421875.
With noise, each sensor gets seeded Gaussian strain noise; the held-out sensor
error states how well the fit recovers strain where no gauge is used.
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common.validate import non_negative
from digitalmodel.subsea.viv_analysis import (
    MaterialProperties,
    TubularMember,
    VIVScreening,
)
from digitalmodel.subsea.viv_analysis.measured_damage import (
    compare_with_prediction,
    strain_damage_rate,
)
from digitalmodel.subsea.viv_analysis.modal_reconstruction import (
    held_out_strain_error,
    reconstruct_strain,
)

LENGTH_M, DIAMETER_M, WALL_M, E_MPA = 50.0, 0.5, 0.02, 207_000.0
REDUCED_VELOCITY = 6.0
MEASURED_AD, PREDICTED_AD = 0.3, 0.4
SENSOR_X_M = (5.0, 12.0, 19.0, 26.0, 33.0, 40.0, 47.0)
FIT_MODES = (1, 2, 3)
HELD_OUT = (3,)  # the sensor at 26 m, next to midspan
CYCLES, SAMPLES_PER_CYCLE = 100, 40
NOISE_STRAIN = 1.0e-5  # synthetic gauge noise, standard deviation [-]
SEED = 5831


def member() -> TubularMember:
    return TubularMember(
        name="synthetic tube", length=LENGTH_M, outer_diameter=DIAMETER_M, wall_thickness=WALL_M,
        material=MaterialProperties(youngs_modulus=E_MPA, density=7850.0),
    )


def synthetic_record(f_n: float, noise_strain: float):
    """Sensor strain (n_sensors, n_times) and times: mode 1 at A/D = 0.3, cosine at f_n."""
    t = np.arange(CYCLES * SAMPLES_PER_CYCLE + 1) / (SAMPLES_PER_CYCLE * f_n)
    x = np.asarray(SENSOR_X_M)
    k = np.pi / LENGTH_M
    amp = MEASURED_AD * DIAMETER_M
    # eps = r * w'' with w = A sin(k x) cos(2 pi f t); sign as modal_reconstruction.
    eps = -(DIAMETER_M / 2) * amp * k**2 * np.outer(np.sin(k * x), np.cos(2 * np.pi * f_n * t))
    if noise_strain > 0.0:
        eps = eps + np.random.default_rng(SEED).normal(0.0, noise_strain, eps.shape)
    return eps, t


def compute(noise_strain: float = NOISE_STRAIN) -> dict:
    """Run the chain; return unrounded values for checking.

    ``noise_strain`` is the standard deviation of the gauge noise [-]: one
    finite real number >= 0 (Python or NumPy, 0 = no noise). Booleans, NaN,
    infinity, None, complex, text and arrays are refused.
    """
    noise_strain = non_negative("noise_strain", noise_strain)
    tube = member()
    screen_calc = VIVScreening()
    f_n = screen_calc.freq_calc.calculate_natural_frequency(tube, mode=1, include_added_mass=True).frequency
    current = REDUCED_VELOCITY * f_n * DIAMETER_M
    screen = screen_calc.screen_member(tube, current_velocity=current, mode=1)

    eps, t = synthetic_record(screen.natural_frequency, noise_strain)
    r = DIAMETER_M / 2
    held = held_out_strain_error(SENSOR_X_M, eps, HELD_OUT, LENGTH_M, r, FIT_MODES)
    fit = reconstruct_strain(SENSOR_X_M, eps, LENGTH_M, r, FIT_MODES)
    measured = strain_damage_rate(fit.strain, t, E_MPA, sn_curve="DNV-D")
    comparison = compare_with_prediction(measured, screen, tube, viv_amplitude_ratio=PREDICTED_AD)
    return {
        "natural_frequency_hz": screen.natural_frequency,
        "current_m_s": current,
        "lock_in_status": screen.lock_in_status,
        "held_out_relative_rms_error": held["relative_rms_error"],
        "condition_number": fit.condition_number,
        "governing_x_m": float(fit.x[measured.governing_index]),
        "measured_damage_per_hour": comparison.measured_damage_per_hour,
        "predicted_damage_per_hour": comparison.predicted_damage_per_hour,
        "predicted_stress_range_mpa": comparison.predicted_stress_range_mpa,
        "fatigue_life_years": float(measured.fatigue_life_years[measured.governing_index]),
        "ratio": comparison.ratio,
        "verdict": comparison.verdict,
    }


if __name__ == "__main__":
    # The S-N curve checks its citation page: set LLM_WIKI_PATH to a wiki holding
    # wikis/engineering-standards/wiki/standards/dnv-rp-c203-2011.md.
    for key, value in compute().items():
        print(f"{key}: {value}")
    print("SYNTHETIC record; reproduction of a public dataset is not established.")

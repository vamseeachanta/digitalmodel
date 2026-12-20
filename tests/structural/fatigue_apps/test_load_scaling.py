"""Load scaling from reference seastates: hand-computed factors (#4982).

Migrated from a test of a ``LoadScaler`` API that ``load_scaling.py`` no
longer has. It now drives ``LoadScalingProcessor`` with two wind and two wave
references and two fatigue seastates. Every expected value is worked out in
the comments: wind factor (V / V_ref)^2, wave factor Hs / Hs_ref, and
effective tension = wind factor x wind tension + wave factor x wave tension.
"""

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.structural.fatigue_apps.load_scaling import LoadScalingProcessor

REFERENCES = pd.DataFrame(
    [
        {
            "env reference": "wind01",
            "Vw [m/s]": 10.0,
            "Wind Dir [deg]": 0.0,
            "Hs [m]": None,
            "Tp [s]": None,
            "Wave Dir [deg]": None,
        },
        {
            "env reference": "wind02",
            "Vw [m/s]": 10.0,
            "Wind Dir [deg]": 90.0,
            "Hs [m]": None,
            "Tp [s]": None,
            "Wave Dir [deg]": None,
        },
        {
            "env reference": "wave01",
            "Vw [m/s]": None,
            "Wind Dir [deg]": None,
            "Hs [m]": 0.5,
            "Tp [s]": 2.0,
            "Wave Dir [deg]": 0.0,
        },
        {
            "env reference": "wave02",
            "Vw [m/s]": None,
            "Wind Dir [deg]": None,
            "Hs [m]": 0.5,
            "Tp [s]": 8.0,
            "Wave Dir [deg]": 0.0,
        },
    ]
)

FATIGUE = pd.DataFrame(
    [
        # FC001: wind 10 deg from wind01 (80 from wind02); Tp 3 s is 1 s from wave01.
        {
            "Wind Speed (m/s)": 5.0,
            "Wind Dir (deg)": 10.0,
            "Hs (m)": 0.25,
            "Tp (s)": 3.0,
            "Wave Dir (deg)": 0.0,
            "Occurrence (%)": 60.0,
        },
        # FC002: wind 10 deg from wind02; Tp 7 s is 1 s from wave02.
        {
            "Wind Speed (m/s)": 20.0,
            "Wind Dir (deg)": 80.0,
            "Hs (m)": 1.0,
            "Tp (s)": 7.0,
            "Wave Dir (deg)": 0.0,
            "Occurrence (%)": 40.0,
        },
    ]
)

TENSIONS = {
    "wind01": [100.0, 110.0, 90.0],
    "wind02": [200.0, 220.0, 180.0],
    "wave01": [50.0, 40.0, 60.0],
    "wave02": [30.0, 20.0, 10.0],
}


@pytest.fixture
def processor(tmp_path):
    def build(max_wind=10.0, max_wave=10.0):
        data = tmp_path / "refs"
        data.mkdir(exist_ok=True)
        for ref, values in TENSIONS.items():
            pd.DataFrame({"Effective Tension (kN)": values}).to_csv(
                data / f"cfg_mwl_{ref}_Strut1.csv", index=False
            )
        REFERENCES.to_csv(tmp_path / "references.csv", index=False)
        FATIGUE.to_csv(tmp_path / "fatigue.csv", index=False)
        config = {
            "input_data": {
                "reference_seastate": {
                    "metadata_file": str(tmp_path / "references.csv"),
                    "data_folder": str(data),
                    "tension_column": "Effective Tension (kN)",
                },
                "fatigue_seastates": {"metadata_file": str(tmp_path / "fatigue.csv")},
            },
            "load_scaling": {
                "validation": {
                    "min_wind_scaling_factor": 0.0,
                    "max_wind_scaling_factor": max_wind,
                    "min_wave_scaling_factor": 0.0,
                    "max_wave_scaling_factor": max_wave,
                }
            },
            "processing": {"time_series": {"time_step_seconds": 0.5}},
        }
        path = tmp_path / f"config_{max_wind}_{max_wave}.yml"
        path.write_text(yaml.safe_dump(config), encoding="utf-8")
        built = LoadScalingProcessor(str(path))
        built.load_input_data()
        return built

    return build


def test_reference_selection_by_direction_and_period(processor):
    p = processor()
    assert p.select_reference_conditions(FATIGUE.iloc[0]) == ("wind01", "wave01")
    assert p.select_reference_conditions(FATIGUE.iloc[1]) == ("wind02", "wave02")


def test_scaling_factors_hand_values(processor):
    p = processor()
    first = p.calculate_scaling_factors(FATIGUE.iloc[0], "wind01", "wave01")
    # (5 / 10)^2 = 0.25; 0.25 / 0.5 = 0.5
    assert (first.wind_factor, first.wave_factor) == pytest.approx((0.25, 0.5))
    # |5 - 10| >= 1 m/s and |0.25 - 0.5| >= 0.05 m
    assert (first.wind_match_quality, first.wave_match_quality) == (
        "approximate",
        "approximate",
    )
    second = p.calculate_scaling_factors(FATIGUE.iloc[1], "wind02", "wave02")
    # (20 / 10)^2 = 4.0; 1.0 / 0.5 = 2.0
    assert (second.wind_factor, second.wave_factor) == pytest.approx((4.0, 2.0))


def test_scaling_factors_are_clipped_to_the_configured_limits(processor):
    second = processor(max_wind=3.0, max_wave=1.5).calculate_scaling_factors(
        FATIGUE.iloc[1], "wind02", "wave02"
    )
    assert (second.wind_factor, second.wave_factor) == pytest.approx((3.0, 1.5))


def test_scaled_effective_tension_hand_values(processor):
    p = processor()
    first = p.apply_scaling("cfg", 0, 1)
    # 0.25 x [100, 110, 90] + 0.5 x [50, 40, 60] = [50.0, 47.5, 52.5] kN
    np.testing.assert_allclose(first.scaled_tension, [50.0, 47.5, 52.5])
    np.testing.assert_allclose(first.time_vector, [0.0, 0.5, 1.0])
    assert first.fatigue_condition == "FC001"
    second = p.apply_scaling("cfg", 1, 1)
    # 4.0 x [200, 220, 180] + 2.0 x [30, 20, 10] = [860, 920, 740] kN
    np.testing.assert_allclose(second.scaled_tension, [860.0, 920.0, 740.0])

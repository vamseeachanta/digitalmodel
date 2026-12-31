"""Load scaling from reference seastates: hand-computed factors (#4982).

Migrated from a test of a ``LoadScaler`` API that ``load_scaling.py`` no
longer has. It now drives ``LoadScalingProcessor`` with two wind and two wave
references and two fatigue seastates. Every expected value is worked out in
the comments: wind factor (V / V_ref)^2, wave factor Hs / Hs_ref, and
effective tension = wind factor x wind tension + wave factor x wave tension.
The last test carries a scaled tension through rainflow counting to Miner
damage on the ABS E (air) curve, also by hand.
"""

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator,
)
from digitalmodel.structural.fatigue_apps.load_scaling import LoadScalingProcessor
from digitalmodel.structural.fatigue_apps.rainflow_counter import RainflowCounter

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


# Stress per unit tension for the damage hand check: a net area of 1000 mm^2,
# so 1 kN / 1000 mm^2 = 1 N/mm^2 = 1 MPa. An assumption of this test only.
MPA_PER_KN = 1.0


def test_damage_under_scaled_tension_hand_values(processor):
    """Scaled tension -> rainflow -> Miner damage, ABS E in air, SCF 1.

    ABS E (air), June 2020, Table 1 as coded: N = 1.04e12 S^-3 above the knee
    and N = 2.30e15 S^-5 below it. The two laws meet at
    S = (2.30e15 / 1.04e12)^(1/2) = 47.03 MPa, N = 1.0e7.
    """
    p = processor()
    calculator = FatigueDamageCalculator(FatigueDamageCalculator.CURVES["ABS_E_AIR"])

    # FC002: [860, 920, 740] kN. Reversals 860 -> 920 -> 740 leave two half
    # cycles: 60 and 180 kN, so 60 and 180 MPa, both above 47.03 MPa.
    second = p.apply_scaling("cfg", 1, 1)
    ranges, counts = RainflowCounter().count_cycles(second.scaled_tension * MPA_PER_KN)
    np.testing.assert_allclose(ranges, [60.0, 180.0])
    np.testing.assert_allclose(counts, [0.5, 0.5])
    # N(60) = 1.04e12 / 216000 = 4.814815e6; N(180) = 1.04e12 / 5.832e6 = 178326.5
    assert calculator.cycles_to_failure(60.0) == pytest.approx(4.814815e6, rel=1e-6)
    assert calculator.cycles_to_failure(180.0) == pytest.approx(178326.5, rel=1e-6)
    # D = 0.5 / 4.814815e6 + 0.5 / 178326.5 = 0.5 (60^3 + 180^3) / 1.04e12
    #   = 0.5 x 6.048e6 / 1.04e12 = 2.907692e-6
    damage = calculator.calculate_damage(ranges, counts)
    assert damage == pytest.approx(2.907692e-6, rel=1e-6, abs=0.0)

    # FC001: [50, 47.5, 52.5] kN. Half cycles of 2.5 and 5 MPa, below the knee:
    # D = 0.5 (2.5^5 + 5^5) / 2.30e15 = 0.5 x 3222.65625 / 2.30e15 = 7.005775e-13
    first = p.apply_scaling("cfg", 0, 1)
    ranges, counts = RainflowCounter().count_cycles(first.scaled_tension * MPA_PER_KN)
    np.testing.assert_allclose(ranges, [2.5, 5.0])
    assert calculator.calculate_damage(ranges, counts) == pytest.approx(
        7.005775e-13, rel=1e-6, abs=0.0
    )

    # The same wind-only history at twice the wind speed: factor (20/10)^2 = 4
    # on every range. On the m = 3 branch the damage rises by 4^3 = 64.
    wind = np.asarray(TENSIONS["wind02"])  # ranges 20 and 40 kN
    base = calculator.calculate_damage(*RainflowCounter().count_cycles(wind * 4.0))
    doubled = calculator.calculate_damage(*RainflowCounter().count_cycles(wind * 16.0))
    # 0.5 (80^3 + 160^3) / 1.04e12 = 2.215385e-6, and 64 times that
    assert base == pytest.approx(2.215385e-6, rel=1e-6, abs=0.0)
    assert doubled == pytest.approx(64 * base, rel=1e-12, abs=0.0)


def test_signed_headings_do_not_beat_an_exact_match(processor):
    p = processor()
    p.reference_metadata.loc[:1, "Wind Dir [deg]"] = [-90, 300]
    p.reference_metadata.loc[2:, "Wave Dir [deg]"] = [-90, 300]
    p.reference_metadata.loc[2:, "Tp [s]"] = 3
    p.fatigue_seastates.loc[0, ["Wind Dir (deg)", "Wave Dir (deg)"]] = 300
    # -90 is 270 degrees, 30 degrees away. Both exact matches are row 02.
    case = p.apply_scaling("cfg", 0, 1)
    # 0.25 * [200,220,180] + 0.5 * [30,20,10] kN.
    np.testing.assert_allclose(case.scaled_tension, [65, 65, 50])


@pytest.mark.parametrize("field,bad", [
    ("Wind Dir (deg)", True), ("Wave Dir (deg)", np.nan), ("Tp (s)", -1),
    ("Tp (s)", 0), ("Tp (s)", None),
])
def test_invalid_match_target(processor, field, bad):
    state = FATIGUE.iloc[0].astype(object)
    state[field] = bad
    with pytest.raises(ValueError):
        processor().select_reference_conditions(state)


@pytest.mark.parametrize("field", ["Wind Dir [deg]", "Wave Dir [deg]", "Tp [s]"])
@pytest.mark.parametrize("bad", [np.nan, True])
def test_no_valid_candidate(processor, field, bad):
    p = processor()
    p.reference_metadata[field] = bad
    with pytest.raises(ValueError):
        p.select_reference_conditions(FATIGUE.iloc[0])


@pytest.mark.parametrize("field", ["Wind Speed (m/s)", "Hs (m)"])
@pytest.mark.parametrize("bad", [-1, True, np.nan, np.inf, None])
def test_invalid_target_magnitude(processor, field, bad):
    state = FATIGUE.iloc[0].astype(object)
    state[field] = bad
    with pytest.raises(ValueError):
        processor().calculate_scaling_factors(state, "wind01", "wave01")


@pytest.mark.parametrize("field", ["Vw [m/s]", "Hs [m]"])
@pytest.mark.parametrize("bad", [0, -1, np.nan, np.inf, True])
def test_invalid_divisor(processor, field, bad):
    p = processor()
    p.reference_metadata[field] = bad
    with pytest.raises(ValueError):
        p.calculate_scaling_factors(FATIGUE.iloc[0], "wind01", "wave01")


@pytest.mark.parametrize("field,bad", [
    ("min_wind_scaling_factor", 11), ("max_wave_scaling_factor", -1),
    ("max_wind_scaling_factor", True), ("min_wave_scaling_factor", np.nan),
])
def test_invalid_clip_limits(processor, field, bad):
    p = processor()
    p.config["load_scaling"]["validation"][field] = bad
    with pytest.raises(ValueError):
        p.apply_scaling("cfg", 0, 1)


@pytest.mark.parametrize("bad", [0, -1, True, None, np.nan])
def test_invalid_step(processor, bad):
    p = processor()
    p.config["processing"]["time_series"]["time_step_seconds"] = bad
    with pytest.raises(ValueError):
        p.apply_scaling("cfg", 0, 1)


def test_negative_index_cannot_label_last_case_fc000(processor):
    with pytest.raises(ValueError):
        processor().apply_scaling("cfg", -1, 1)


@pytest.mark.parametrize("values", [[100], [100, np.nan, 90], [True, False, True], []])
def test_invalid_reference_history(processor, tmp_path, values):
    p = processor()
    pd.DataFrame({"Effective Tension (kN)": values}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    with pytest.raises(ValueError, match="sample"):
        p.apply_scaling("cfg", 0, 1)


@pytest.mark.parametrize("column,values", [
    ("Effective Tension (N)", [100000, 110000, 90000]),
    ("Tension [N]", [100000, 110000, 90000]),
    ("Effective Tension (MN)", [0.1, 0.11, 0.09]),
])
def test_reference_units_converted_to_kn(processor, tmp_path, column, values):
    p = processor()
    p.config["input_data"]["reference_seastate"]["tension_column"] = column
    pd.DataFrame({column: values}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    # First point is 0.25 * 100000 / 1000 + 0.5 * 50 = 50 kN.
    np.testing.assert_allclose(p.apply_scaling("cfg", 0, 1).scaled_tension, [50, 47.5, 52.5])


def test_negative_reference_period_cannot_win(processor):
    p = processor()
    p.reference_metadata.loc[2:, "Tp [s]"] = [-1, 10]
    # At 3 s the only physical candidate is 10 s, despite the smaller gap to -1.
    assert p.select_reference_conditions(FATIGUE.iloc[0]) == ("wind01", "wave02")


def test_documented_rainflow_hand_off_reads_the_written_tension_files(processor, tmp_path):
    """LOAD_SCALING_DOCUMENTATION.md 'Integration with Pipeline' runs as written.

    The bundled writer puts ``tension_data/*_tension.csv`` under
    ``output.base_folder``; the old ``*.npz`` pattern found no file and the
    summary raised ``KeyError: 'total_cycles'``.
    """
    import re
    from pathlib import Path

    from digitalmodel.structural.fatigue_apps import rainflow_counting

    doc = (Path(rainflow_counting.__file__).parent / "LOAD_SCALING_DOCUMENTATION.md").read_text(
        encoding="utf-8"
    )
    block = doc.split("## Integration with Pipeline", 1)[1].split("## References", 1)[0]
    call = re.search(r'process_batch\("([^"]+)", pattern="([^"]+)"\)', block)
    assert call, block
    folder, pattern = call.groups()
    assert folder == "output/scaled_loads/tension_data" and pattern == "*_tension.csv"

    p = processor()
    base = tmp_path / "output" / "scaled_loads"
    p.config["output"] = {"base_folder": str(base)}
    p.results = [p.apply_scaling("cfg", 1, 1)]
    p.save_outputs()

    counter = rainflow_counting.RainflowCounter(output_dir=str(tmp_path / "cycles"))
    with pytest.raises(KeyError, match="total_cycles"):
        counter.process_batch(base, pattern="*.npz")
    summary = counter.process_batch(tmp_path / folder, pattern=pattern)
    assert list(summary["file"]) == ["cfg_FC002_Strut1_tension.csv"]
    # [860, 920, 740] kN: half cycles of 60 and 180 kN
    assert summary["total_cycles"].iloc[0] == pytest.approx(1.0)
    assert summary["max_range"].iloc[0] == pytest.approx(180.0)


@pytest.mark.parametrize("column", ["Tension (MN) at Vessel End", "Tension_MN"])
def test_audit597_force_unit_in_channel_name(processor, tmp_path, column):
    p = processor()
    p.config["input_data"]["reference_seastate"]["tension_column"] = column
    pd.DataFrame({column: [0.1, 0.11, 0.09]}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    # 0.1 MN = 100 kN, so the first load is 0.25 * 100 + 0.5 * 50.
    np.testing.assert_allclose(p.apply_scaling("cfg", 0, 1).scaled_tension, [50, 47.5, 52.5])


def test_audit597_pounds_force_are_not_kn(processor, tmp_path):
    p = processor()
    column = "Effective Tension (lbf)"
    p.config["input_data"]["reference_seastate"]["tension_column"] = column
    pd.DataFrame({column: [100, 110, 90]}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    with pytest.raises(ValueError, match="lbf"):
        p.apply_scaling("cfg", 0, 1)


@pytest.mark.parametrize("times", [[0, 1, 2], [0, 0.25, 1], [0, 0, 1], [0, np.nan, 1]])
def test_audit597_incompatible_sample_times(processor, tmp_path, times):
    p = processor()
    for ref, ts in [("wind01", times), ("wave01", [0, 0.5, 1])]:
        pd.DataFrame({"Time": ts, "Effective Tension (kN)": TENSIONS[ref]}).to_csv(
            tmp_path / f"refs/cfg_mwl_{ref}_Strut1.csv", index=False
        )
    # The second sum needs both samples at 0.5 s.
    with pytest.raises(ValueError, match="time"):
        p.apply_scaling("cfg", 0, 1)


def test_audit597_preserve_reference_times(processor, tmp_path):
    p = processor()
    for ref in ["wind01", "wave01"]:
        pd.DataFrame({"time": [5, 5.5, 6], "Effective Tension (kN)": TENSIONS[ref]}).to_csv(
            tmp_path / f"refs/cfg_mwl_{ref}_Strut1.csv", index=False
        )
    case = p.apply_scaling("cfg", 0, 1)
    assert case.time_vector.tolist() == [5, 5.5, 6]
    assert case.scaled_tension.tolist() == [50, 47.5, 52.5]


def test_audit597_duplicate_reference_speed(processor):
    p = processor()
    # Same file, two divisors. (5/20)^2 = 1/16 but (5/10)^2 = 1/4.
    p.reference_metadata.loc[0, ["Wind Dir [deg]", "Vw [m/s]"]] = [90, 20]
    p.reference_metadata.loc[1, ["Wind Dir [deg]", "env reference"]] = [10, "wind01"]
    with pytest.raises(ValueError, match="wind01"):
        p.apply_scaling("cfg", 0, 1)


def test_audit597_fresh_histories_on_repeat_run(processor, tmp_path):
    p = processor()
    p.config["input_data"]["vessel_configurations"] = {"configs": [{"id": "cfg"}], "struts": [1]}
    p.config["output"] = {"base_folder": str(tmp_path / "out")}
    p.run()
    pd.DataFrame({"Effective Tension (kN)": [200, 220, 180]}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    p.run()
    # Replacing 100 kN with 200 kN adds 0.25 * 100 = 25 kN.
    assert p.results[0].scaled_tension[0] == 75
    assert len(p.results) == 2


@pytest.mark.parametrize("column,values", [
    ("Tension_MN_at_Vessel_End", [0.1, 0.11, 0.09]),
    ("Tension_N_at_Vessel_End", [100000, 110000, 90000]),
    ("Tension MN at Vessel End", [0.1, 0.11, 0.09]),
    ("TENSION ON VESSEL (kN)", [100, 110, 90]),
    ("Effective Tension at Vessel End", [100, 110, 90]),
    ("effective_tension", [100, 110, 90]),
    ("Tension", [100, 110, 90]),
])
def test_delimited_force_units(processor, tmp_path, column, values):
    p = processor()
    p.config["input_data"]["reference_seastate"]["tension_column"] = column
    pd.DataFrame({column: values}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    # SI prefixes M = 10^6 and k = 10^3. The wind term is [25, 27.5, 22.5] kN.
    case = p.apply_scaling("cfg", np.int32(0), np.int32(1))
    np.testing.assert_allclose(case.scaled_tension, [50, 47.5, 52.5])


@pytest.mark.parametrize("column", [
    "Tension_lbf_at_Vessel_End", "Tension_MN_at_Vessel_End (kN)",
    "Tension_mN_at_Vessel_End", "Tension [kN/m]", "Tension (MN]", "Tension_N/m",
    "Tension_GN_at_Vessel_End",
])
def test_unsupported_or_conflicting_force_units(processor, tmp_path, column):
    p = processor()
    p.config["input_data"]["reference_seastate"]["tension_column"] = column
    pd.DataFrame({column: TENSIONS["wind01"]}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    with pytest.raises(ValueError, match="units"):
        p.apply_scaling("cfg", 0, 1)


@pytest.mark.parametrize("wind", [
    {"time_s": [0, 1, 2]}, {"time_s": [np.nan] * 3},
    {"time_ms": [0, 500, 1000]}, {"Time [min]": [0, 0.5, 1]},
    {"Elapsed Time (ms)": [0, 500, 1000]},
    {"Time": [0, 0.5, 1], "time_s": [0, 1, 2]},
])
def test_explicit_time_cannot_fall_back_to_grid(processor, tmp_path, wind):
    p = processor()
    for ref, columns in [("wind01", wind), ("wave01", {"Time": [0, 0.5, 1]})]:
        pd.DataFrame({**columns, "Effective Tension (kN)": TENSIONS[ref]}).to_csv(
            tmp_path / f"refs/cfg_mwl_{ref}_Strut1.csv", index=False
        )
    with pytest.raises(ValueError, match="time"):
        p.apply_scaling("cfg", 0, 1)


def test_recorded_seconds_take_precedence_over_matching_grid(processor, tmp_path):
    p = processor()
    # Only waves have timestamps. Their first sample is within 1 ns of grid zero.
    times = [1e-9, 0.5, 1]
    pd.DataFrame({"time_s": times, "Effective Tension (kN)": TENSIONS["wave01"]}).to_csv(
        tmp_path / "refs/cfg_mwl_wave01_Strut1.csv", index=False
    )
    np.testing.assert_array_equal(p.apply_scaling("cfg", 0, 1).time_vector, times)


@pytest.mark.parametrize("field,bad", [
    ("config", None), ("env_ref", "../wind01"), ("strut", np.timedelta64(1, "s")),
    ("strut", np.bool_(True)),
])
def test_invalid_reference_file_identifiers(processor, field, bad):
    args = dict(config="cfg", env_ref="wind01", strut=1)
    args[field] = bad
    with pytest.raises(ValueError, match=field):
        processor().load_reference_data(**args)


@pytest.mark.parametrize("bad", [np.timedelta64(1, "ns"), np.complex128(0.5 + 1j)])
def test_time_step_must_be_a_real_magnitude(processor, bad):
    p = processor()
    p.config["processing"]["time_series"]["time_step_seconds"] = bad
    with pytest.raises(ValueError, match="time_step_seconds"):
        p.apply_scaling("cfg", 0, 1)


def test_duration_is_not_a_fatigue_index(processor):
    with pytest.raises(ValueError, match="fatigue_idx"):
        processor().apply_scaling("cfg", np.timedelta64(1, "s"), 1)


def test_missing_tension_row_cannot_shift_history(processor, tmp_path):
    p = processor()
    path = tmp_path / "refs/cfg_mwl_wind01_Strut1.csv"
    path.write_text("Effective Tension (kN)\n100\n\n110\n90\n", encoding="utf-8")
    with pytest.raises(ValueError, match="tension"):
        p.apply_scaling("cfg", 0, 1)


@pytest.mark.parametrize("entry", ["apply_scaling", "run"])
@pytest.mark.parametrize("column", [
    "tension_t", "Tension_klbf", "Tension_klbf_at_Vessel_End",
    "tension_te", "max_tension_te", "Tension_Te_at_Vessel_End", "Tension_te (kN)",
    "Tension_unknown",
])
def test_reject_non_kn_force_markings(processor, tmp_path, entry, column):
    p = processor()
    p.config["input_data"]["reference_seastate"]["tension_column"] = column
    p.config["input_data"]["vessel_configurations"] = {"configs": [{"id": "cfg"}], "struts": [1]}
    p.config["output"] = {"base_folder": str(tmp_path / "out")}
    pd.DataFrame({column: [10, 11, 9]}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    with pytest.raises(ValueError, match="Unsupported tension units"):
        if entry == "run":
            p.run()
        else:
            p.apply_scaling("cfg", 0, 1)
    assert not p.results


@pytest.mark.parametrize("entry", ["apply_scaling", "run"])
@pytest.mark.parametrize("wind_header", ["t_s", "Seconds"])
def test_short_time_header_cannot_hide_misalignment(processor, tmp_path, entry, wind_header):
    p = processor()
    p.config["input_data"]["vessel_configurations"] = {"configs": [{"id": "cfg"}], "struts": [1]}
    p.config["output"] = {"base_folder": str(tmp_path / "out")}
    for ref, header, times in [("wind01", wind_header, [0, 1, 2]), ("wave01", "Time", [0, 0.5, 1])]:
        pd.DataFrame({header: times, "Effective Tension (kN)": TENSIONS[ref]}).to_csv(
            tmp_path / f"refs/cfg_mwl_{ref}_Strut1.csv", index=False
        )
    # At 1 s the wind is 110 kN, not the third sample of 90 kN.
    with pytest.raises(ValueError, match="sample times must match"):
        if entry == "run":
            p.run()
        else:
            p.apply_scaling("cfg", 0, 1)
    assert not p.results


@pytest.mark.parametrize("header", ["t_s", " seconds "])
def test_short_time_header_preserves_recorded_seconds(processor, tmp_path, header):
    p = processor()
    times = np.array([5, 6, 7], dtype=np.int32)
    for ref in ("wind01", "wave01"):
        pd.DataFrame({header: times, "Effective Tension (kN)": TENSIONS[ref]}).to_csv(
            tmp_path / f"refs/cfg_mwl_{ref}_Strut1.csv", index=False
        )
    case = p.apply_scaling("cfg", np.int32(0), np.int32(1))
    np.testing.assert_array_equal(case.time_vector, times)


@pytest.mark.parametrize("extra", [
    {"t_s": [0, np.nan, 1]}, {"t_s": [None] * 3}, {"t_ms": [0, 500, 1000]},
    {"t_s": [0, 0.5, 1], "Time": [0, 0.5, 1]},
    {"Seconds": [0, np.nan, 1]}, {"Seconds": [None] * 3},
    {"Seconds": [0, 0.5, 1], "Time": [0, 0.5, 1]},
    {"Seconds": [0, "bad", 1]}, {"Seconds": [True, False, True]},
])
def test_invalid_short_time_column(processor, tmp_path, extra):
    p = processor()
    pd.DataFrame({**extra, "Effective Tension (kN)": TENSIONS["wind01"]}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    with pytest.raises(ValueError, match="time"):
        p.apply_scaling("cfg", 0, 1)


def test_reference_csv_cannot_shift_tension_into_index(processor, tmp_path):
    p = processor()
    path = tmp_path / "refs/cfg_mwl_wind01_Strut1.csv"
    path.write_text("Effective Tension (kN)\n100,0\n110,0\n90,0\n", encoding="utf-8")
    with pytest.raises(ValueError, match="fields"):
        p.apply_scaling("cfg", 0, 1)


@pytest.mark.parametrize("header", [
    "SimulationTime", "DateTime", "Timestamp", "Time (sec)", "Elapsed sec",
])
@pytest.mark.parametrize("entry", ["apply_scaling", "run"])
def test_embedded_time_header_cannot_fall_back_to_grid(processor, tmp_path, header, entry):
    p = processor()
    for ref, column, ts in [("wind01", header, [0, 1, 2]), ("wave01", "Time", [0, 0.5, 1])]:
        pd.DataFrame({column: ts, "Effective Tension (kN)": TENSIONS[ref]}).to_csv(
            tmp_path / f"refs/cfg_mwl_{ref}_Strut1.csv", index=False
        )
    # At 1 s the recorded samples give 0.25 x 110 + 0.5 x 60 = 57.5 kN, not
    # the 47.5 kN of the 0.5 s grid.
    with pytest.raises(ValueError, match="time"):
        if entry == "run":
            p.config["input_data"]["vessel_configurations"] = {
                "configs": [{"id": "cfg"}], "struts": [1]}
            p.config["output"] = {"base_folder": str(tmp_path / "out")}
            p.run()
        else:
            p.apply_scaling("cfg", 0, 1)


@pytest.mark.parametrize("entry", ["apply_scaling", "run"])
def test_duplicate_tension_header_is_refused(processor, tmp_path, entry):
    p = processor()
    path = tmp_path / "refs/cfg_mwl_wind01_Strut1.csv"
    path.write_text(
        "Effective Tension (kN),Effective Tension (kN)\n10,100\n11,110\n9,90\n",
        encoding="utf-8",
    )
    # The first channel gives 27.5 kN and the second 50 kN at 0 s.
    with pytest.raises(ValueError, match="Duplicate"):
        if entry == "run":
            p.config["input_data"]["vessel_configurations"] = {
                "configs": [{"id": "cfg"}], "struts": [1]}
            p.config["output"] = {"base_folder": str(tmp_path / "out")}
            p.run()
        else:
            p.apply_scaling("cfg", 0, 1)


def test_unrelated_columns_keep_grid(processor, tmp_path):
    p = processor()
    pd.DataFrame({"Section": [1, 2, 3], "Effective Tension (kN)": TENSIONS["wind01"]}).to_csv(
        tmp_path / "refs/cfg_mwl_wind01_Strut1.csv", index=False
    )
    case = p.apply_scaling("cfg", np.int32(0), 1)
    np.testing.assert_allclose(case.scaled_tension, [50, 47.5, 52.5])
    np.testing.assert_allclose(case.time_vector, [0, 0.5, 1])

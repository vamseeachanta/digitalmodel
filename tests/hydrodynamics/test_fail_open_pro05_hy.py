"""Fail-closed regressions for hydrodynamics top-level modules (PRO-05, issue #4979).

Each test reproduces one HY-NN fail-open finding (plus PS-18) and asserts that
the invalid input is refused or explicitly flagged instead of returning a
favourable result.
"""

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics import sloshing
from digitalmodel.hydrodynamics.fender_design import rom_accidental_factor
from digitalmodel.hydrodynamics.forced_roll_damping import (
    ForcedRollDataError,
    forced_roll_coefficients,
)
from digitalmodel.hydrodynamics.interpolator import CoefficientsInterpolator
from digitalmodel.hydrodynamics.models import (
    EnvironmentalConditions,
    MatrixDOF,
    RAOData,
    VesselProperties,
    WaveParameters,
    WaveSpectrumType,
)
from digitalmodel.hydrodynamics.ocimf_loading import OCIMFLoading
from digitalmodel.hydrodynamics.seakeeping import operability_analysis
from digitalmodel.hydrodynamics.utube_tank import (
    UTubeGeometry,
    natural_period,
    optimize_conduit_area,
)
from digitalmodel.hydrodynamics.wang_passing_ship import WangVessel, wang_passing_forces
from digitalmodel.hydrodynamics.wave_spectra import (
    MIN_BAND_ENERGY_FRACTION,
    SpectrumBandCoverageError,
    WaveSpectra,
)

NAN = float("nan")


# ---------------------------------------------------------------- HY-01


@pytest.mark.parametrize(
    "kwargs",
    [
        {"fill_depth": NAN},
        {"excitation_periods": [NAN]},
        {"excitation_periods": [-8.0]},
        {"resonance_tolerance": NAN},
        {"resonance_tolerance": -1.0},
        {"g": NAN},
    ],
)
def test_hy01_sloshing_invalid_inputs_do_not_report_no_resonance(kwargs):
    base = {"fill_depth": 10.0, "length": 40.0, "excitation_periods": [8.0]}
    base.update(kwargs)
    with pytest.raises(ValueError):
        sloshing.screen_tank("rectangular", **base)


def test_hy01_sloshing_without_excitation_is_not_evaluated():
    result = sloshing.screen_tank("rectangular", 10.0, length=40.0)
    assert result.resonance is None
    assert result.resonance_status.startswith("NOT_EVALUATED")
    out = sloshing.router(
        {"sloshing": {"geometry": "rectangular", "length": 40.0, "fill_depth": 10.0}}
    )
    assert out["resonance"] is None
    # Valid input still reports resonance against the 8.84 s fundamental.
    hit = sloshing.screen_tank(
        "rectangular", 10.0, length=40.0, excitation_periods=[8.0]
    )
    assert hit.resonance is True


# ---------------------------------------------------------------- HY-02


def test_hy02_wave_spectrum_band_excluding_peak_is_refused():
    ws = WaveSpectra()
    with pytest.raises(ValueError, match="excludes the spectral peak"):
        ws.jonswap(4.0, 10.0, freq_min=1.5, freq_max=3.0)
    with pytest.raises(ValueError, match="frequency band"):
        ws.pierson_moskowitz(4.0, 10.0, freq_max=0.3)
    # A band holding the peak but only a sliver of the energy is refused too.
    with pytest.raises(ValueError, match="holds"):
        ws.bretschneider(4.0, 10.0, freq_min=0.6, freq_max=0.7)
    omega, spectrum = ws.jonswap(4.0, 10.0)
    stats = ws.spectrum_statistics(omega, spectrum)
    assert stats["Hs_m"] == pytest.approx(4.0, rel=1e-6)


# ---------------------------------------------------------------- HY-03


def _rao(freqs, dirs, amp_fn, phase_fn=None):
    freqs = np.asarray(freqs, dtype=float)
    dirs = np.asarray(dirs, dtype=float)
    amps = np.zeros((len(freqs), len(dirs), 6))
    phases = np.zeros_like(amps)
    for i, f in enumerate(freqs):
        for j, d in enumerate(dirs):
            amps[i, j, :] = amp_fn(f, d)
            if phase_fn is not None:
                phases[i, j, :] = phase_fn(i, j)
    interp = CoefficientsInterpolator()
    interp.load_raos(RAOData(freqs, dirs, amps, phases))
    return interp


def test_hy03_rao_interpolation_refuses_frequency_extrapolation():
    heave = dict(zip([0.3, 0.5, 0.7, 0.9, 1.1], [1.0, 0.9, 0.5, 0.15, 0.05]))
    interp = _rao([0.3, 0.5, 0.7, 0.9, 1.1], [0.0, 90.0], lambda f, d: heave[f])
    for method in ("cubic", "linear"):
        with pytest.raises(ValueError, match="outside the tabulated range"):
            interp.interpolate_rao_1d(
                np.array([0.1, 1.5]), 0.0, MatrixDOF.HEAVE, method
            )
    with pytest.raises(ValueError, match="outside the tabulated range"):
        interp.interpolate_all_dofs(np.array([2.0]), np.array([0.0]))
    with pytest.raises(ValueError, match="outside the tabulated range"):
        interp.frequency_interpolation(
            np.array([0.3, 0.5, 0.7]), np.array([1.0, 0.9, 0.5]), np.array([2.0])
        )
    amp, _ = interp.interpolate_rao_1d(np.array([0.4]), 0.0, MatrixDOF.HEAVE, "linear")
    assert amp[0] == pytest.approx(0.95)


def test_hy03_rao_heading_wraps_and_refuses_untabulated_sector():
    def sway(f, d):
        return abs(math.sin(math.radians(d)))

    half = _rao([0.4, 0.6], [0.0, 45.0, 90.0, 135.0, 180.0], sway)
    # 270 deg and -45 deg lie in the untabulated 180-360 deg sector.
    with pytest.raises(ValueError, match="outside the tabulated heading coverage"):
        half.interpolate_rao_2d(np.array([0.5]), np.array([270.0]), MatrixDOF.SWAY)
    with pytest.raises(ValueError, match="outside the tabulated heading coverage"):
        half.interpolate_rao_2d(np.array([0.5]), np.array([-45.0]), MatrixDOF.SWAY)
    # A full-circle grid is periodic: -45 deg equals 315 deg.
    full = _rao([0.4, 0.6], np.arange(0.0, 360.0, 45.0), sway)
    amp, _ = full.interpolate_rao_2d(
        np.array([0.5]), np.array([-45.0, 337.5]), MatrixDOF.SWAY
    )
    assert amp[0, 0] == pytest.approx(math.sin(math.radians(45.0)))
    assert amp[0, 1] == pytest.approx(0.5 * math.sin(math.radians(45.0)))
    assert np.all(amp >= 0.0)


# ---------------------------------------------------------------- PS-18


def test_ps18_rao_phase_interpolated_across_wrap_is_180_not_0():
    def phase(i, j):
        return 170.0 if i == 0 else -170.0

    interp = _rao([0.5, 1.0], [0.0, 90.0], lambda f, d: 1.0, phase)
    out = interp.interpolate_all_dofs(np.array([0.75]), np.array([0.0]))
    wrapped = (out.phases[0, 0, :] + 180.0) % 360.0 - 180.0
    assert np.allclose(np.abs(wrapped), 180.0)
    _, ph1d = interp.interpolate_rao_1d(
        np.array([0.75]), 0.0, MatrixDOF.HEAVE, "linear"
    )
    assert abs((ph1d[0] + 180.0) % 360.0 - 180.0) == pytest.approx(180.0)

    # Phases tabulated on 0..360 keep that convention.
    def phase360(i, j):
        return 350.0 if i == 0 else 10.0

    interp = _rao([0.5, 1.0], [0.0, 90.0], lambda f, d: 1.0, phase360)
    out = interp.interpolate_all_dofs(np.array([0.75]), np.array([0.0]))
    phases = out.phases[0, 0, :]
    assert np.all((phases >= 0.0) & (phases < 360.0))
    assert np.allclose((phases + 180.0) % 360.0 - 180.0, 0.0, atol=1e-9)


def test_hy03_descending_frequency_grid_is_interpolated_not_clamped():
    # Review of #5002: a grid tabulated high-to-low must not be clamped to
    # its first/last entries (amplitude equal to frequency).
    interp = _rao([0.8, 0.6, 0.4, 0.2], [0.0, 90.0], lambda f, d: f)
    targets = np.array([0.3, 0.5, 0.7])
    amp2d, _ = interp.interpolate_rao_2d(targets, np.array([0.0]), MatrixDOF.HEAVE)
    assert amp2d[:, 0] == pytest.approx(targets)
    amp1d, _ = interp.interpolate_rao_1d(targets, 0.0, MatrixDOF.HEAVE, "linear")
    assert amp1d == pytest.approx(targets)
    with pytest.raises(ValueError, match="outside the tabulated range"):
        interp.interpolate_rao_2d(np.array([0.9]), np.array([0.0]), MatrixDOF.HEAVE)


def test_ps18_zero_amplitude_motion_with_opposite_phases_is_interpolated():
    # A motion with zero amplitude (sway in head seas) can carry phases that
    # alternate 0/180 deg; the phase is irrelevant and must not abort all DOFs.
    def amp(f, d):
        return np.array([0.0, 0.0, 1.0, 0.0, 0.5, 0.0])

    def phase(i, j):
        # Zero-amplitude DOFs alternate 0/180 deg; heave and pitch do not.
        flip = 0.0 if i % 2 == 0 else 180.0
        return np.array([flip, flip, 10.0, flip, 20.0, flip])

    interp = _rao([0.4, 0.6, 0.8], [0.0, 90.0], amp, phase)
    out = interp.interpolate_all_dofs(np.array([0.5, 0.7]), np.array([0.0]))
    assert np.allclose(out.amplitudes[:, 0, MatrixDOF.SWAY.value], 0.0)
    assert np.allclose(out.phases[:, 0, MatrixDOF.SWAY.value], 0.0)
    assert np.allclose(out.amplitudes[:, 0, MatrixDOF.HEAVE.value], 1.0)
    _, ph = interp.interpolate_rao_1d(
        np.array([0.5]), 0.0, MatrixDOF.SWAY, "linear"
    )
    assert ph[0] == pytest.approx(0.0)
    # A non-zero motion with opposite phases on adjacent samples is refused.
    def phase_heave(i, j):
        return 0.0 if i % 2 == 0 else 180.0

    heave = _rao([0.4, 0.6, 0.8], [0.0, 90.0], lambda f, d: 1.0, phase_heave)
    with pytest.raises(ValueError, match="phase is undefined"):
        heave.interpolate_rao_1d(np.array([0.5]), 0.0, MatrixDOF.HEAVE, "linear")


# ---------------------------------------------------------------- HY-04


def test_hy04_operability_refuses_multiple_criteria():
    f = np.linspace(0.2, 2.0, 50)
    rao = np.ones(50)
    sd = [{"hs": 3.0, "tp": 10.0, "probability": 1.0}]
    with pytest.raises(ValueError, match="exactly one"):
        operability_analysis(f, rao, sd, {"heave": 10.0, "roll_deg": 0.001})
    with pytest.raises(ValueError, match="exactly one"):
        operability_analysis(f, rao, sd, {})
    assert operability_analysis(f, rao, sd, {"heave": 10.0})["operability_pct"] == 100.0


def test_hy02_band_refusal_is_specific():
    ws = WaveSpectra()
    with pytest.raises(SpectrumBandCoverageError, match="holds"):
        ws.bretschneider(4.0, 10.0, freq_min=0.6, freq_max=0.7)
    assert MIN_BAND_ENERGY_FRACTION == 0.5


def test_hy02_operability_marks_out_of_band_sea_state_not_evaluated():
    f = np.linspace(0.4, 2.0, 81)
    rao = np.ones_like(f)
    sd = [
        {"hs": 1.0, "tp": 8.0, "probability": 0.5},   # operable (amplitude ~0.5 m vs 1 m)
        {"hs": 4.0, "tp": 8.0, "probability": 0.3},   # non-operable (~2 m)
        {"hs": 2.0, "tp": 20.0, "probability": 0.2},  # peak 0.314 rad/s < 0.4
    ]
    result = operability_analysis(f, rao, sd, {"heave": 1.0})
    # The not-evaluated cell is not counted operable (lower bound); the upper
    # bound counts it operable.
    assert result["operability_pct"] == pytest.approx(50.0)
    assert result["operability_upper_pct"] == pytest.approx(70.0)
    assert result["not_evaluated_probability"] == pytest.approx(0.2)
    rows = result["sea_state_results"]
    assert [r["operable"] for r in rows] == [True, False, None]
    assert "excludes the spectral peak" in rows[2]["not_evaluated_reason"]

    complete = operability_analysis(f, rao, sd[:2], {"heave": 1.0})
    assert complete["not_evaluated_probability"] == 0.0
    assert complete["operability_pct"] == complete["operability_upper_pct"]


# ---------------------------------------------------------------- HY-05


def test_hy05_newman_drift_requires_period_independence_opt_in():
    vessel = VesselProperties("t", 250, 45, 16, 150000)
    with pytest.raises(NotImplementedError, match="QTF"):
        OCIMFLoading().newman_drift_force(vessel, 4, 5, 90)
    out = OCIMFLoading().newman_drift_force(
        vessel, 4, 5, 90, accept_period_independent=True
    )
    assert out["period_dependent"] is False
    assert "placeholder" in out["basis"]


# ---------------------------------------------------------------- HY-06


def test_hy06_wind_area_estimate_is_flagged_and_zero_freeboard_refused():
    ocimf = OCIMFLoading()
    estimated = ocimf.wind_load(VesselProperties("t", 250, 45, 16, 150000), 20, 90)
    assert estimated["area_estimated"] is True
    assert "0.3 x beam" in estimated["area_basis"]
    with pytest.raises(ValueError, match="freeboard"):
        ocimf.wind_load(
            VesselProperties("t", 250, 45, 16, 150000, freeboard=0.0), 20, 90
        )
    with pytest.raises(ValueError, match="freeboard"):
        ocimf.estimate_wind_area(
            VesselProperties("t", 250, 45, 16, 150000, freeboard=0.0)
        )
    declared = ocimf.wind_load(
        VesselProperties("t", 250, 45, 16, 150000, freeboard=20.0), 20, 90
    )
    assert declared["area_estimated"] is False


# ---------------------------------------------------------------- HY-07


@pytest.mark.parametrize("kwargs", [{"n_images": -1}, {"n_nodes": 1}])
def test_hy07_wang_negative_images_do_not_give_zero_force(kwargs):
    with pytest.raises(ValueError):
        wang_passing_forces(
            [0.0, 50.0],
            60.0,
            WangVessel(200, 300),
            WangVessel(250, 400),
            5.0,
            1025.0,
            depth=20.0,
            **kwargs,
        )


# ---------------------------------------------------------------- HY-08


def test_hy08_utube_nan_inputs_are_refused():
    g = UTubeGeometry(3, 2, 1.5, 6)
    common = dict(
        vessel_roll_period=12.0,
        hull_damping_ratio=0.05,
        tank_authority=0.1,
        geometry=g,
        area_bounds=(0.2, 2.0),
        samples=3,
    )
    for name in ("tank_authority", "hull_damping_ratio", "vessel_roll_period"):
        with pytest.raises(ValueError):
            optimize_conduit_area(**{**common, name: NAN})
    with pytest.raises(ValueError):
        UTubeGeometry(3, 2, NAN, 6)
    with pytest.raises(ValueError):
        natural_period(leg_area=6.0, conduit_area=NAN, fill_depth=1.5)


# ---------------------------------------------------------------- HY-09


def test_hy09_forced_roll_negative_skip_cycles_is_refused():
    t = np.linspace(0.0, 30.0, 600)
    roll = 0.1 * np.sin(t)
    moment = -5.0 * 0.1 * np.cos(t)
    assert forced_roll_coefficients(t, roll, moment, 1.0, 0.0).damping == pytest.approx(
        5.0, rel=1e-2
    )
    for skip in (-3.0, NAN):
        with pytest.raises(ForcedRollDataError, match="skip_cycles"):
            forced_roll_coefficients(t, roll, moment, 1.0, skip)


# ---------------------------------------------------------------- HY-10


@pytest.mark.parametrize(
    "args",
    [
        (NAN, True, 0.15, 100),
        (5e4, True, NAN, 100),
        (5e4, "no", 0.15, 100),
        (5e4, True, 0.15, NAN),
        (5e4, True, 0.15, 100, 0.0),
        (5e4, True, 0.15, 100, NAN),
    ],
)
def test_hy10_rom_accidental_factor_validates_inputs(args):
    assert rom_accidental_factor(5e4, True, 0.15, 100) == pytest.approx(1.5)
    with pytest.raises(ValueError):
        rom_accidental_factor(*args)


def test_hy02_vessel_workflow_reports_undetermined_operability(tmp_path):
    # Second review of #5002: two sea states of probability 0.5, one at
    # Tp 30 s outside the RAO band, 60 % required. Lower bound 50 %, upper
    # bound 100 %: the screen is not determined.
    from digitalmodel.vessel_seakeeping.workflow import router

    freqs = [0.4, 0.6, 0.8, 1.0, 1.2, 1.4, 1.6, 1.8, 2.0]

    def cfg(required, states):
        return {
            "vessel_seakeeping": {
                "vessel": "test",
                "spectrum_type": "jonswap",
                "required_operability_pct": required,
                "output_dir": str(tmp_path / f"out{required}"),
                "rao_frequency_rad_s": freqs,
                "sea_states": states,
                "dofs": [{
                    "name": "heave", "unit": "m",
                    "rao_amplitude": [1.0] * len(freqs), "criterion": 5.0,
                }],
            }
        }

    states = [
        {"hs": 1.0, "tp": 8.0, "probability": 0.5},
        {"hs": 1.0, "tp": 30.0, "probability": 0.5},
    ]
    out = router(cfg(60.0, states))["vessel_seakeeping"]
    heave = out["dofs"][0]
    assert heave["operability_pct"] == pytest.approx(50.0)
    assert heave["operability_upper_pct"] == pytest.approx(100.0)
    assert heave["not_evaluated_pct"] == pytest.approx(50.0)
    assert "spectral peak" in heave["not_evaluated_reason"]
    assert heave["status"] == "not_evaluated"
    assert out["screening_status"] == "not_evaluated"
    # The summary CSV and the sea-state CSV carry the bounds and the reason.
    import csv

    from digitalmodel.vessel_seakeeping.workflow import REPO_ROOT

    def read_csv(path):
        path = Path(path)
        path = path if path.is_absolute() else REPO_ROOT / path
        with path.open(encoding="utf-8", newline="") as stream:
            return list(csv.DictReader(stream))

    (summary_row,) = read_csv(out["summary_csv"])
    assert float(summary_row["operability_pct"]) == pytest.approx(50.0)
    assert float(summary_row["operability_upper_pct"]) == pytest.approx(100.0)
    assert float(summary_row["not_evaluated_pct"]) == pytest.approx(50.0)
    assert "spectral peak" in summary_row["not_evaluated_reason"]
    assert summary_row["status"] == "not_evaluated"
    state_rows = read_csv(out["results_csv"])
    assert [r["not_evaluated_reason"] == "" for r in state_rows] == [True, False]
    assert "spectral peak" in state_rows[1]["not_evaluated_reason"]
    # A requirement above the upper bound still fails, and one at or below
    # the lower bound passes.
    assert router(cfg(40.0, states))["vessel_seakeeping"]["screening_status"] == "pass"
    strict = cfg(60.0, states)
    strict["vessel_seakeeping"]["dofs"][0]["criterion"] = 0.01
    # Lower bound 0 %, upper bound 50 % < 60 %: fails whatever the gap holds.
    assert router(strict)["vessel_seakeeping"]["screening_status"] == "fail"
    full = router(cfg(60.0, states[:1]))["vessel_seakeeping"]
    assert full["screening_status"] == "pass"
    assert full["dofs"][0]["not_evaluated_pct"] == 0.0


def test_ps18_amplitude_noise_on_a_zero_motion_carries_no_phase():
    # Second review of #5002, finding 2: sway noise of 1e-12 with phases of
    # 0/180 deg is zero relative to heave (same kind) and must not make
    # interpolate_all_dofs refuse all six motions.
    def amp(f, d):
        return np.array([0.0, 1e-12, 1.0, 1e-14, 0.5, 0.0])

    def phase(i, j):
        flip = 0.0 if i % 2 == 0 else 180.0
        return np.array([0.0, flip, 10.0, flip, 20.0, 0.0])

    interp = _rao([0.4, 0.6, 0.8], [0.0, 90.0], amp, phase)
    out = interp.interpolate_all_dofs(np.array([0.5, 0.7]), np.array([0.0]))
    assert np.allclose(out.phases[:, 0, MatrixDOF.SWAY.value], 0.0)
    assert np.allclose(out.phases[:, 0, MatrixDOF.ROLL.value], 0.0)
    assert np.allclose(out.amplitudes[:, 0, MatrixDOF.HEAVE.value], 1.0)
    _, ph = interp.interpolate_rao_1d(np.array([0.5]), 0.0, MatrixDOF.SWAY, "linear")
    assert ph[0] == pytest.approx(0.0)


# ---------------------------------------------------------------- HY-13


@pytest.mark.parametrize("shape", ["jonswap", "pierson_moskowitz", "bretschneider", "issc"])
@pytest.mark.parametrize("hs, tp", [(-4.0, 10.0), (NAN, 10.0), (4.0, NAN), (4.0, 0.0), (4.0, -10.0)])
def test_hy13_generators_refuse_invalid_hs_and_tp(shape, hs, tp):
    """Hs enters squared, so -4 m used to return the 4 m spectrum."""
    with pytest.raises(ValueError):
        getattr(WaveSpectra(), shape)(hs, tp)


@pytest.mark.parametrize("gamma", [-1.0, 0.2, 7.01, NAN])
def test_hy13_jonswap_gamma_outside_one_to_seven_is_refused(gamma):
    with pytest.raises(ValueError, match="Gamma"):
        WaveSpectra().jonswap(4.0, 10.0, gamma=gamma)
    with pytest.raises(ValueError, match="Gamma"):
        WaveParameters(WaveSpectrumType.JONSWAP, 4.0, 10.0, gamma=gamma)


def test_hy13_valid_limits_still_evaluate():
    ws = WaveSpectra()
    for gamma in (1.0, 7.0):
        omega, density = ws.jonswap(4.0, 10.0, gamma=gamma)
        assert ws.significant_height_from_spectrum(omega, density) == pytest.approx(4.0)
    _, calm = ws.jonswap(0.0, 10.0)
    assert not calm.any()


@pytest.mark.parametrize("hs, tp", [(NAN, 10.0), (4.0, NAN), (math.inf, 10.0)])
def test_hy13_wave_parameters_refuse_non_finite(hs, tp):
    with pytest.raises(ValueError):
        WaveParameters(WaveSpectrumType.JONSWAP, hs, tp)


@pytest.mark.parametrize("bad", [-1.0, NAN, math.inf])
def test_hy13_moments_refuse_invalid_density(bad):
    omega = np.linspace(0.2, 2.0, 10)
    density = np.ones_like(omega)
    density[4] = bad
    ws = WaveSpectra()
    for call in (ws.spectral_moment, ws.wave_power, ws.significant_height_from_spectrum):
        with pytest.raises(ValueError, match="finite and nonnegative"):
            call(omega, density)


def test_hy13_descending_frequencies_do_not_give_negative_power():
    omega = np.linspace(0.2, 2.0, 10)
    with pytest.raises(ValueError, match="ascending"):
        WaveSpectra().wave_power(omega[::-1], np.ones_like(omega))


def test_hy13_bin_masked_in_either_array_is_not_checked():
    """Both intervals next to the masked bin drop out; 3 to 4 rad/s at density 1 gives 1."""
    ws = WaveSpectra()
    mask = [False, True, False, False]
    by_density = ws.spectral_moment(
        np.array([1.0, NAN, 3.0, 4.0]), np.ma.array(np.ones(4), mask=mask))
    by_frequency = ws.spectral_moment(
        np.ma.array([1.0, 2.0, 3.0, 4.0], mask=mask), np.array([1.0, -1.0, 1.0, 1.0]))
    assert by_density == pytest.approx(1.0)
    assert by_frequency == pytest.approx(1.0)


# ---------------------------------------------------------------- HY-14


@pytest.mark.parametrize("index", range(4))
def test_hy14_vessel_properties_refuse_nan(index):
    values = [250.0, 45.0, 16.0, 150000.0]
    values[index] = NAN
    with pytest.raises(ValueError, match="finite"):
        VesselProperties("t", *values)


@pytest.mark.parametrize(
    "field",
    [
        "wind_speed",
        "current_speed",
        "water_density",
        "air_density",
        "wind_direction",
        "current_direction",
        "wave_direction",
    ],
)
def test_hy14_environment_refuses_nan(field):
    with pytest.raises(ValueError, match="finite"):
        EnvironmentalConditions(**{field: NAN})


def test_hy14_rao_lookup_outside_the_table_is_refused():
    freq = np.linspace(0.2, 1.0, 9)
    amplitudes = np.zeros((9, 1, 6))
    amplitudes[:, 0, 2] = np.linspace(0.99, 0.01, 9)
    rao = RAOData(freq, np.array([0.0]), amplitudes, np.zeros_like(amplitudes))
    for outside in (0.01, 0.19, 1.01, 5.0, NAN):
        with pytest.raises(ValueError, match="outside the tabulated"):
            rao.get_rao(outside, 0.0, MatrixDOF.HEAVE)
    assert rao.get_rao(0.2, 0.0, MatrixDOF.HEAVE)[0] == pytest.approx(0.99)
    assert rao.get_rao(1.0, 0.0, MatrixDOF.HEAVE)[0] == pytest.approx(0.01)


@pytest.mark.parametrize("method", ["extract_rao_at_frequency", "extract_rao_at_direction"])
@pytest.mark.parametrize("value,tolerance", [(NAN, 1), (0.5, NAN), (0.5, math.inf)])
def test_missing_rao_query(method, value, tolerance):
    interp = _rao([0.5, 0.6, 0.7, 0.8], [0, 90], lambda f, d: f)
    with pytest.raises(ValueError):
        getattr(interp, method)(value, tolerance)


def test_missing_rao_heading_1d():
    interp = _rao([0.5], [0, 90], lambda f, d: 0.1)
    with pytest.raises(ValueError):
        interp.interpolate_rao_1d(np.array([0.5]), NAN, MatrixDOF.HEAVE)


def test_missing_rao_table_heading():
    with pytest.raises(ValueError):
        _rao([1], [0, NAN], lambda f, d: 3 if d == 0 else 1)


def test_matrix_asymmetry():
    from digitalmodel.hydrodynamics.models import HydrodynamicMatrix

    damping = np.eye(6)
    damping[0, 1] = 4  # quadratic form on (1,-1,0,...) is -2
    assert not HydrodynamicMatrix(1, damping, "damping").is_positive_definite


def test_box_wetted_area():
    box = VesselProperties("Box", 100, 20, 5, 10250, block_coefficient=1)
    assert box.estimated_wetted_surface == 100 * 20 + 2 * (100 + 20) * 5

"""Fail-closed regressions for hydrodynamics top-level modules (PRO-05, issue #4979).

Each test reproduces one HY-NN fail-open finding (plus PS-18) and asserts that
the invalid input is refused or explicitly flagged instead of returning a
favourable result.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics import sloshing
from digitalmodel.hydrodynamics.fender_design import rom_accidental_factor
from digitalmodel.hydrodynamics.forced_roll_damping import (
    ForcedRollDataError,
    forced_roll_coefficients,
)
from digitalmodel.hydrodynamics.interpolator import CoefficientsInterpolator
from digitalmodel.hydrodynamics.models import MatrixDOF, RAOData, VesselProperties
from digitalmodel.hydrodynamics.ocimf_loading import OCIMFLoading
from digitalmodel.hydrodynamics.seakeeping import operability_analysis
from digitalmodel.hydrodynamics.utube_tank import (
    UTubeGeometry,
    natural_period,
    optimize_conduit_area,
)
from digitalmodel.hydrodynamics.wang_passing_ship import WangVessel, wang_passing_forces
from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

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

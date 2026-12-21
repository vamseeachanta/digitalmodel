"""MEDIUM findings PS-15, PS-17 and PS-22 of the fail-open audit #4979."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.planing_hull import PlaningHullGeometry, compute_rao
from digitalmodel.hydrodynamics.planing_hull import solver as planing_solver
from digitalmodel.hydrodynamics.planing_hull.solver import PlaningMotionSolver
from digitalmodel.hydrodynamics.river_currents import profiles
from digitalmodel.hydrodynamics.wave_spectrum.workflow import router

NAN = math.nan


# -- PS-15: planing hull ------------------------------------------------------------


@pytest.fixture
def hull():
    return PlaningHullGeometry(
        length=0.6096, beam=0.1219, deadrise=20.0, chine_height=0.04, lcg=0.3048
    )


def test_ps15_estimates_are_named(hull):
    estimated = PlaningMotionSolver(hull).assumptions
    assert any("mass" in a for a in estimated)
    assert any("pitch inertia" in a for a in estimated)
    given = PlaningMotionSolver(hull, mass_kg=2.0, iyy_kg_m2=0.05)
    assert (given._mass, given._iyy) == (2.0, 0.05)
    assert not any("mass" in a or "inertia" in a for a in given.assumptions)
    assert any("no speed-dependent planing lift" in a for a in given.assumptions)
    rao = compute_rao(hull, speed=3.0, wave_freq=4.0, wave_steepness=0.0)
    assert rao.assumptions == estimated


@pytest.mark.parametrize("name", ["mass_kg", "iyy_kg_m2"])
@pytest.mark.parametrize("value", [0.0, -1.0, NAN])
def test_ps15_supplied_mass_is_checked(hull, name, value):
    with pytest.raises(ValueError, match=name):
        PlaningMotionSolver(hull, **{name: value})


def test_ps15_harmonic_fit_is_exact_between_fft_bins():
    """y = 1 + 2 cos(wt + 0.3) + 0.5 cos(2wt - 1) over 2.4 periods."""
    omega = 7.3
    t = 5.0 + np.arange(0.0, 2.4 * 2 * math.pi / omega, 0.01)
    y = 1 + 2 * np.cos(omega * t + 0.3) + 0.5 * np.cos(2 * omega * t - 1.0)
    (a1, p1), (a2, p2) = planing_solver._harmonics(t, y, omega)
    assert (a1, p1, a2, p2) == pytest.approx((2.0, 0.3, 0.5, -1.0), abs=1e-10)


def test_ps15_rao_does_not_depend_on_the_window(hull):
    """The nearest-bin FFT gave heave 15.69 for 10 periods and 22.34 for 30."""
    case = dict(speed=3.0, wave_freq=4.0, wave_steepness=0.05, n_strips=10, dt=0.01)
    short = compute_rao(hull, n_periods=10, **case)
    longer = compute_rao(hull, n_periods=20, **case)
    assert short.heave_rao == pytest.approx(longer.heave_rao, rel=0.005)
    assert short.pitch_rao == pytest.approx(longer.pitch_rao, rel=0.005)
    assert short.heave_phase == pytest.approx(longer.heave_phase, abs=0.01)


# -- PS-17: river profiles ----------------------------------------------------------


@pytest.mark.parametrize(
    "call, name",
    [
        (lambda: profiles.power_law_profile(2.0, NAN, 2.0), "total_depth"),
        (lambda: profiles.power_law_profile(2.0, 5.0, NAN), "surface_velocity"),
        (lambda: profiles.power_law_profile(2.0, 5.0, 1.0, NAN), "exponent_m"),
        (lambda: profiles.power_law_depth_averaged(5.0, NAN), "surface_velocity"),
        (lambda: profiles.log_law_profile(NAN, 0.1, 0.01), "height_above_bed"),
        (lambda: profiles.log_law_profile(1.0, NAN, 0.01), "shear_velocity"),
        (lambda: profiles.log_law_depth_averaged(NAN, 0.1, 0.01), "total_depth"),
        (lambda: profiles.river_velocity_profile(3, NAN, surface_velocity=1.0), "total_depth"),
        (lambda: profiles.river_velocity_profile(3, 5.0), "surface_velocity"),
        (
            lambda: profiles.river_velocity_profile(3, 5.0, model="log_law"),
            "requires shear_velocity, roughness_height",
        ),
    ],
)
def test_ps17_missing_or_bad_input_is_named(call, name):
    with pytest.raises(ValueError, match=name):
        call()


# -- PS-22: wave-spectrum workflow --------------------------------------------------


def _run(tmp_path, **changes):
    settings = {
        "spectrum": "jonswap", "Hs": 4.0, "Tp": 10.0, "gamma": 3.3,
        "output_dir": str(tmp_path),
        "frequency_grid": {"start": 0.2, "stop": 2.0, "num": 181},
    }
    settings.update(changes)
    return router({"wave_spectrum": settings})["wave_spectrum"]


def test_ps22_gamma_is_required_for_jonswap(tmp_path):
    with pytest.raises(ValueError, match="gamma is required"):
        _run(tmp_path, gamma=None)
    assert _run(tmp_path, spectrum="pm", gamma=None)["gamma"] is None


@pytest.mark.parametrize("num", [2.9, NAN, "181", True, None])
def test_ps22_num_must_be_an_integer(tmp_path, num):
    grid = {"start": 0.2, "stop": 2.0, "num": num}
    with pytest.raises(ValueError, match="num must be an integer"):
        _run(tmp_path, frequency_grid=grid)


def test_ps22_truncated_band_is_reported(tmp_path):
    """Pierson-Moskowitz m0 share below w is exp(-1.25 (wp/w)^4): 0.773 at 1.485 wp."""
    peak = 2 * math.pi / 10.0
    grid = {"start": 0.01 * peak, "stop": 1.485 * peak, "num": 400}
    cut = _run(tmp_path, spectrum="pm", frequency_grid=grid)
    assert cut["Hs_check"] == pytest.approx(4.0)  # rescaled, so it shows nothing
    assert cut["band_energy_fraction"] == pytest.approx(
        math.exp(-1.25 / 1.485**4), abs=0.003
    )
    assert _run(tmp_path)["band_energy_fraction"] > 0.98

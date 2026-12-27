"""Synthetic VIV cases. SI units, steel modulus in MPa."""
import inspect
import json
import math

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.subsea.viv_analysis.cli import cli
from digitalmodel.subsea.viv_analysis.fatigue import VIVFatigueCalculator
from digitalmodel.subsea.viv_analysis.frequency_calculator import FrequencyCalculator
from digitalmodel.subsea.viv_analysis.models import (
    BoundaryCondition, CurrentProfile, CurrentProfileType, FluidProperties,
    MaterialProperties, TubularMember,
)
from digitalmodel.subsea.viv_analysis.riser import viv_amplitude_response, viv_fatigue_damage
from digitalmodel.subsea.viv_analysis.screening import VIVScreening
from digitalmodel.subsea.viv_analysis.vortex_shedding import VortexSheddingAnalyzer


@pytest.fixture
def tube():
    return TubularMember("tube", 30, .3, .015, MaterialProperties(207000, 7850))


def custom(depths, speeds):
    return CurrentProfile(CurrentProfileType.CUSTOM, .1, depths=depths, velocities=speeds)


def test_cli_governing_mode(tmp_path):
    path = tmp_path / "screen.json"
    run = CliRunner().invoke(cli, [
        "screening", "--length", "60", "--diameter", ".3", "--thickness", ".015",
        "--current", "2", "--output", str(path),
    ])
    assert run.exit_code == 0
    result = json.loads(path.read_text())
    assert result["lock_in_status"] == "lock-in" and "LOCK-IN" in run.output
    assert result["mode"] == 2
    assert result["reduced_velocity"] == round(2 / (.3 * .696212), 2)


@pytest.mark.parametrize("factor,speed", [(1.25, .41), (2, .35)])
def test_updated_span(tube, factor, speed):
    tube.effective_length_factor = factor
    result = VIVScreening().screen_member(tube, speed)
    # Pinned Euler-Bernoulli frequency varies with inverse span squared.
    assert result.natural_frequency == pytest.approx(.696212 / factor**2)
    assert result.lock_in_status == "lock-in"


def test_buoyant_top_governs(tube):
    tube.length, tube.wall_thickness = 100, .006
    tube.boundary_condition, tube.top_tension = BoundaryCondition.TENSION_CONTROLLED, 5000
    calc = FrequencyCalculator()
    assert calc.calculate_effective_tension(5000, tube, depth=100) == pytest.approx(33400, abs=1)
    assert not calc.check_stability(tube, min_tension=10000)


def test_miner_cycle_product():
    # C203 (2011), D in air at 100 MPa
    damage = VIVFatigueCalculator().calculate_damage(100, np.uint16(2), np.uint16(36000))
    assert damage == pytest.approx(72000 / (10**12.164 / 100**3))


@pytest.mark.parametrize("diameter,wall,modulus", [(0,.015,207000), (.3,.15,207000),
                                                 (.3,0,207000), (.3,.015,0)])
def test_stress_requires_section(tube, diameter, wall, modulus):
    tube.outer_diameter, tube.wall_thickness = diameter, wall
    tube.material.youngs_modulus = modulus
    with pytest.raises(ValueError):
        VIVFatigueCalculator().calculate_stress_range(member=tube, viv_amplitude_ratio=.5)


def test_cantilever_wavelength(tube):
    tube.length, tube.boundary_condition = 10, BoundaryCondition.CANTILEVER
    result = FrequencyCalculator().calculate_natural_frequency(tube)
    assert result.wavelength == pytest.approx(20 * math.pi / 1.875)  # beta L, first root


@pytest.mark.parametrize("mode", [1.5, True])
@pytest.mark.parametrize("ends", [BoundaryCondition.PINNED_PINNED, BoundaryCondition.TENSION_CONTROLLED])
def test_discrete_modes(tube, mode, ends):
    tube.boundary_condition, tube.top_tension = ends, 100000
    with pytest.raises(ValueError, match="Mode"):
        FrequencyCalculator().calculate_natural_frequency(tube, mode)


def test_unsigned_rms(tube):
    tube.length = 10
    profile = CurrentProfile(CurrentProfileType.UNIFORM, np.uint8(16))
    result = VIVScreening(FluidProperties(1.225, 1.5e-5)).screen_with_current_profile(
        tube, profile, use_max_current=False, vr_min=4, vr_max=8)
    assert result.reduced_velocity == pytest.approx(16 / (8.135655 * .3))
    assert result.lock_in_status == "lock-in"


def test_unordered_rms(tube):
    with pytest.raises(ValueError, match="increasing"):
        VIVScreening().screen_with_current_profile(tube, custom([30, 0], [1.2, .1]), use_max_current=False)


@pytest.mark.parametrize("key", ["depths", "velocities"])
def test_missing_knot(tube, key):
    profile = custom([0, 15, 30], [.1, 0, .1])
    setattr(profile, key, np.ma.array(getattr(profile, key), mask=[0, 1, 0]))
    with pytest.raises(ValueError):
        VIVScreening().screen_with_current_profile(tube, profile)


def test_null_option(tube):
    peak = custom([0, 14.5, 15, 15.5, 30], [.1, .1, 1.2, .1, .1])
    with pytest.raises(ValueError, match="use_max_current"):
        VIVScreening().screen_with_current_profile(tube, peak, use_max_current=None)


@pytest.mark.parametrize("stress,cycles", [([], []), ([False], [2e6]), ([1e8], [np.bool_(False)])])
def test_fatigue_requires_data(stress, cycles):
    with pytest.raises(ValueError):
        viv_fatigue_damage(stress, cycles, environment="air")


def test_skop_griffin_basis():
    # Vandiver (1993), Eq. 3, mass per unit length divided by rho D².
    assert "8 * pi^2 * St^2 * m* * zeta" in viv_amplitude_response.__doc__
    ks = 8 * math.pi**2 * .2**2 * 5 * .05
    assert viv_amplitude_response(6, ks) == pytest.approx(1.11705, abs=5e-6)


def test_peak_fit_provenance():
    assert "unverified" in viv_amplitude_response.__doc__
    assert "Vandiver 1993, Eq 9" not in inspect.getsource(viv_amplitude_response)
    assert viv_amplitude_response(6, 1) == pytest.approx(1.29 / 1.21)


def profile_results(tube, profile, count=20):
    return VortexSheddingAnalyzer().analyze_with_profile(tube, profile, count, .2)


def test_reversed_profile(tube):
    with pytest.raises(ValueError, match="increasing"):
        profile_results(tube, custom([30, 15, 0], [.2, 2, .2]), 3)


def test_between_sample_peak(tube):
    tube.length, tube.outer_diameter = 100, .5
    profile = custom([0, 45, 50, 55, 100], [.2, .2, 2, .2, .2])
    results = profile_results(tube, profile)
    assert VortexSheddingAnalyzer().dominant_shedding_frequency(results) == pytest.approx(.2 * 2 / .5)
    with pytest.raises(ValueError):
        profile_results(tube, custom([0, 49, 50, 51, 100], [.2, .2, np.nan, .2, .2]))


@pytest.mark.parametrize("length,count", [(np.nan, 3), (0, 3), (-1, 3), (100, True), (100, 1), (100, 2.5)])
def test_profile_grid(tube, length, count):
    tube.length = length
    with pytest.raises(ValueError):
        profile_results(tube, CurrentProfile(CurrentProfileType.UNIFORM, 1), count)


@pytest.mark.parametrize("diameter,speed,nu", [(True, 1, 1e-6), (.5, True, 1e-6), (.5, 1, np.bool_(True))])
def test_reynolds_flags(diameter, speed, nu):
    with pytest.raises(ValueError):
        VortexSheddingAnalyzer(FluidProperties(kinematic_viscosity=nu)).reynolds_number(diameter, speed)


@pytest.mark.parametrize("method", ["dominant_shedding_frequency", "rms_shedding_frequency"])
@pytest.mark.parametrize("bad", [np.nan, -2])
def test_invalid_frequency(tube, method, bad):
    results = profile_results(tube, CurrentProfile(CurrentProfileType.UNIFORM, 1), 2)
    results[-1].shedding_frequency = bad
    with pytest.raises(ValueError):
        getattr(VortexSheddingAnalyzer(), method)(results)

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


def test_damage_rejects_wrong_checkout_revision_then_retries(tmp_path, monkeypatch):
    """The same calculator must retry validation after the checkout metadata is corrected."""
    from digitalmodel.citations import CitationResolutionError
    from digitalmodel.subsea.viv_analysis.sn_parameters import SN_CITATION

    checkout = tmp_path / "checkout"
    page = checkout / "knowledge" / SN_CITATION.wiki_path
    page.parent.mkdir(parents=True)
    metadata = (tmp_path / SN_CITATION.wiki_path).read_text(encoding="utf-8")
    page.write_text(metadata.replace("2011-10", "wrong-edition"), encoding="utf-8")
    monkeypatch.setenv("LLM_WIKI_PATH", str(checkout))
    calc = VIVFatigueCalculator()
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch:revision"):
        calc.calculate_damage(100, np.uint16(2), np.uint16(36000))
    page.write_text(metadata, encoding="utf-8")
    assert calc.calculate_damage(100, np.uint16(2), np.uint16(36000)) == pytest.approx(72000 / 10**6.164)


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


@pytest.mark.parametrize("field", ["density", "wall_thickness", "outer_diameter"])
def test_stability_refuses_nan_section(tube, field):
    # 100 m tube, OD 0.3 m, wall 6 mm, top 5,000 N, minimum 1,000 N (review round 2, point 1).
    tube.length, tube.wall_thickness = 100, .006
    tube.boundary_condition, tube.top_tension = BoundaryCondition.TENSION_CONTROLLED, 5000
    if field == "density":
        tube.material.density = float("nan")
    else:
        setattr(tube, field, float("nan"))
    with pytest.raises(ValueError):
        FrequencyCalculator().check_stability(tube, min_tension=1000)


@pytest.mark.parametrize("bad", [True, np.bool_(True), None, float("nan"), np.timedelta64(1, "s"), "1"])
def test_stability_refuses_bad_min_tension(tube, bad):
    tube.boundary_condition, tube.top_tension = BoundaryCondition.TENSION_CONTROLLED, 5000
    with pytest.raises((TypeError, ValueError)):
        FrequencyCalculator().check_stability(tube, min_tension=bad)


def test_stability_accepts_numpy_integer(tube):
    tube.length, tube.wall_thickness = 100, .006
    tube.boundary_condition, tube.top_tension = BoundaryCondition.TENSION_CONTROLLED, np.int32(5000)
    assert FrequencyCalculator().check_stability(tube, min_tension=np.int32(1000))


def test_redundant_knots_keep_rms():
    # 100 m, OD 0.5 m, St 0.2, 20 samples, U(z) = 2 - 0.02 z, so f = 0.8 - 0.008 z Hz.
    # Mean of f^2 on the grid: 0.64 * sum(j^2, j=0..19) / 19^2 / 20 = 0.64 * 2470 / 7220.
    member = TubularMember("m", 100, .5, .02, MaterialProperties(207000, 7850))
    analyzer = VortexSheddingAnalyzer()
    expected = math.sqrt(.64 * 2470 / 7220)
    assert expected == pytest.approx(.467918, abs=1e-6)
    for depths in ([0, 100], [0, *range(90, 100), 100]):
        speeds = [2 - .02 * z for z in depths]
        results = analyzer.analyze_with_profile(member, custom(depths, speeds), 20, strouhal_number=.2)
        assert analyzer.rms_shedding_frequency(results) == pytest.approx(expected, rel=1e-12)
        assert analyzer.dominant_shedding_frequency(results) == pytest.approx(.8)


def test_rms_needs_a_grid_result():
    member = TubularMember("m", 100, .5, .02, MaterialProperties(207000, 7850))
    analyzer = VortexSheddingAnalyzer()
    results = analyzer.analyze_with_profile(member, custom([0, 50, 100], [1, 2, 1]), 2, strouhal_number=.2)
    assert analyzer.dominant_shedding_frequency(results) == pytest.approx(.8)
    with pytest.raises(ValueError):
        analyzer.rms_shedding_frequency([r for r in results if r.peak_only])


@pytest.mark.parametrize("count", [np.int32(2), np.int64(5)])
def test_profile_numpy_integer_count(count):
    member = TubularMember("m", 100, .5, .02, MaterialProperties(207000, 7850))
    results = VortexSheddingAnalyzer().analyze_with_profile(member, custom([0, 100], [1, 1]), count, strouhal_number=.2)
    assert len(results) == int(count)


@pytest.mark.parametrize("column", ["depths", "velocities"])
@pytest.mark.parametrize("bad", [
    np.array(["2026-12-27", "2026-12-28"], dtype="datetime64[ns]"),
    np.array([1, 2], dtype="timedelta64[s]"),
    [0, True], [0, np.bool_(True)], [0, np.nan], [0, None], None,
    np.array([0, 1 + 1j]), ["0", "1"], [0, "bad"],
    np.ma.array([0, 1], mask=[False, True]),
])
@pytest.mark.parametrize("route", ["rms", "shedding"])
def test_invalid_custom_column(tube, column, bad, route):
    profile = custom(np.array([0, 30], dtype=np.int32), [.1, 1.2])
    setattr(profile, column, bad)
    with pytest.raises(ValueError, match=column):
        if route == "rms":
            VIVScreening().screen_with_current_profile(tube, profile, use_max_current=False)
        else:
            profile_results(tube, profile)

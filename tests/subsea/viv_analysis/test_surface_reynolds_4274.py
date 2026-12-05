"""Audit items 13 and 14: coefficient applicability and surface selection."""
import math

import pytest

from digitalmodel.subsea.viv_analysis import VortexSheddingAnalyzer, FrequencyCalculator, BoundaryCondition, MaterialProperties, TubularMember


@pytest.mark.parametrize('reynolds', [0, -1, 100, 999.999, math.nan, math.inf, -math.inf, '', None])
def test_lookup_rejects_unqualified_reynolds(reynolds):
    with pytest.raises(ValueError, match='reynolds_number'):
        VortexSheddingAnalyzer().strouhal_from_reynolds(reynolds)


@pytest.mark.parametrize('surface', ['strkaed', '', None, 'SMOOTH'])
def test_unknown_surface_lists_choices(surface):
    with pytest.raises(ValueError, match='surface_roughness.*smooth.*straked'):
        VortexSheddingAnalyzer().strouhal_from_reynolds(1e5, surface)


@pytest.mark.parametrize('surface,coefficient', [('smooth', .20), ('rough', .21), ('straked', .17), ('helical_strake', .16)])
def test_supported_surfaces_preserve_shedding_equation(surface, coefficient):
    analyzer = VortexSheddingAnalyzer()
    st = analyzer.strouhal_from_reynolds(1000, surface)
    assert analyzer.shedding_frequency(.5, 1., st) == pytest.approx(coefficient * 1 / .5)


def test_re100_benchmark_requires_explicit_coefficient():
    # Independent checked-in benchmark, not a low-Re correlation.
    analyzer = VortexSheddingAnalyzer()
    assert analyzer.shedding_frequency(.5, 1., .1655) == pytest.approx(.331)
    with pytest.raises(ValueError, match='reynolds_number'):
        analyzer.strouhal_from_reynolds(100)


def test_subsea_item3_already_uses_cantilever_mode2_root():
    # The existing 4.694 tabulation solves cosh(beta)*cos(beta)=-1 to rounding.
    beta = 4.694
    assert abs(math.cosh(beta)*math.cos(beta)+1) < .01
    member = TubularMember('dry', 100., .5, .05, MaterialProperties(207000., 7850.),
                           boundary_condition=BoundaryCondition.CANTILEVER)
    inertia = math.pi * (.5**4-.4**4) / 64
    mass = 7850 * math.pi * (.5**2-.4**2) / 4
    expected = beta**2 / (2*math.pi*100**2) * math.sqrt(207e9*inertia/mass)
    result = FrequencyCalculator().calculate_natural_frequency(member, mode=2, include_added_mass=False)
    assert result.frequency == pytest.approx(expected)


@pytest.fixture
def member():
    return TubularMember('synthetic', 100., .5, .05, MaterialProperties(207000., 7850.))


def test_zero_current_member_and_profile_preserve_base(member):
    from digitalmodel.subsea.viv_analysis.models import CurrentProfile, CurrentProfileType
    from digitalmodel.subsea.viv_analysis.screening import VIVScreening
    analyzer = VortexSheddingAnalyzer()
    profile = CurrentProfile(CurrentProfileType.UNIFORM, 0.)
    results = analyzer.analyze_with_profile(member, profile, n_points=3)
    assert analyzer.analyze_member(member, 0.).shedding_frequency == 0.
    assert all(row.shedding_frequency == 0. and row.reynolds_number == 0. for row in results)
    assert analyzer.dominant_shedding_frequency(results) == 0.
    assert analyzer.rms_shedding_frequency(results) == 0.
    screen = VIVScreening().screen_member(member, 0.)
    assert screen.reduced_velocity == 0.
    assert screen.is_susceptible is False


def test_zero_current_member_bypasses_lookup(member, monkeypatch):
    analyzer = VortexSheddingAnalyzer()
    def unavailable(*args, **kwargs):
        pytest.fail('zero current must not request Strouhal')
    monkeypatch.setattr(analyzer, 'strouhal_from_reynolds', unavailable)
    result = analyzer.analyze_member(member, 0.)
    assert result.shedding_frequency == 0.
    assert result.strouhal_number == .2
    assert not hasattr(result, 'strouhal_qualified')
    assert not hasattr(result, 'strouhal_reason')


@pytest.mark.parametrize('reynolds', [100., 999.999])
def test_low_re_member_and_profile_reject_unqualified_correlation(member, reynolds):
    from digitalmodel.subsea.viv_analysis.models import CurrentProfile, CurrentProfileType
    analyzer = VortexSheddingAnalyzer()
    speed = reynolds * analyzer.fluid.kinematic_viscosity / member.outer_diameter
    profile = CurrentProfile(CurrentProfileType.CUSTOM, 0., depths=[0, 50, 100], velocities=[0., speed, 1.])
    for operation in (lambda: analyzer.analyze_member(member, speed),
                      lambda: analyzer.analyze_with_profile(member, profile, n_points=3)):
        with pytest.raises(ValueError, match='reynolds_number') as error:
            operation()
        message = str(error.value)
        for basis in ('1000', 'no qualified coefficient', 'Re=100', '0.1655', '0.164', 'general correlation'):
            assert basis in message


def test_low_re_explicit_override_preserves_base(member):
    result = VortexSheddingAnalyzer().analyze_member(member, .001, strouhal_number=.1655)
    assert result.shedding_frequency == pytest.approx(.1655 * .001 / .5)


def test_low_re_subsea_screen_default_explicit_coefficient_bypasses_lookup(member, monkeypatch):
    from digitalmodel.subsea.viv_analysis.screening import VIVScreening
    from digitalmodel.subsea.viv_analysis.models import FluidProperties
    screening = VIVScreening(fluid=FluidProperties(kinematic_viscosity=.01))
    def unavailable(*args, **kwargs):
        pytest.fail('default explicit coefficient must not request automatic Strouhal')
    monkeypatch.setattr(screening.shedding_calc, 'strouhal_from_reynolds', unavailable)
    fn = screening.freq_calc.calculate_natural_frequency(member).frequency
    speed = 6 * fn * member.outer_diameter
    result = screening.screen_member(member, speed)
    assert result.reduced_velocity == pytest.approx(6.)
    assert result.is_susceptible is True
    assert result.shedding_frequency == pytest.approx(.2 * speed / member.outer_diameter)


@pytest.mark.parametrize('surface', ['strkaed', '', None, 'SMOOTH'])
@pytest.mark.parametrize('speed', [0., .001, 1.])
def test_automatic_member_rejects_unknown_surface(member, surface, speed):
    with pytest.raises(ValueError, match='surface_roughness.*smooth.*straked'):
        VortexSheddingAnalyzer().analyze_member(member, speed, surface_condition=surface)


@pytest.mark.parametrize('speed', [0., .001])
def test_explicit_coefficient_ignores_automatic_surface(member, speed):
    result = VortexSheddingAnalyzer().analyze_member(member, speed, strouhal_number=.1655, surface_condition='unselected')
    assert result.strouhal_number == .1655
    assert result.shedding_frequency == pytest.approx(.1655 * speed / member.outer_diameter)

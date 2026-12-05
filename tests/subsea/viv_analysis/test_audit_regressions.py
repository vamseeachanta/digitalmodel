"""Independent numerical and invalid-input regressions for the VIV audit."""
from dataclasses import asdict, replace
import math

import pytest

from digitalmodel.citations import Citation, CitationResolutionError
from digitalmodel.subsea.viv_analysis import (
    BoundaryCondition, FrequencyCalculator, STEEL_CARBON, TubularMember,
    VIVFatigueCalculator, VIVScreening, VortexSheddingAnalyzer,
)


@pytest.fixture
def member():
    return TubularMember('uniform-tube', 50.0, 0.5, 0.025, STEEL_CARBON)


def test_d_air_endurance_and_damage():
    # DNV-RP-C203 October 2011 Table 2-1 / Eq. (2.4.1):
    # log10 N = 12.164 - 3*2 = 6.164; N = 1,458,814.2603 cycles.
    calc = VIVFatigueCalculator()
    assert calc.calculate_allowable_cycles(100.0) == pytest.approx(1.46e6, rel=0.01)
    assert calc.calculate_damage(100.0, 0.5, 86400) == pytest.approx(
        0.029613091382755, rel=1e-9,
    )
    assert calc.calculate_fatigue_life(100.0, 0.5) == pytest.approx(
        0.09245406876793, rel=1e-9,
    )


def test_d_air_knee_and_second_slope():
    # Table 2-1: knee = 10^7 cycles, S_k = 10^((12.164-7)/3)
    # = 52.64211545408 MPa. Rounded intercepts permit a 0.2% knee mismatch.
    calc = VIVFatigueCalculator()
    assert calc.SN_CURVES['DNV-D'].knee == 1e7
    for stress in (52.64211545408 - 1e-5, 52.64211545408 + 1e-5):
        assert calc.calculate_allowable_cycles(stress) == pytest.approx(1e7, rel=0.002)
    # log10 N(30) = 15.606 - 5 log10(30) = 8.2203873028
    assert calc.calculate_allowable_cycles(30.0) == pytest.approx(166109215.213006, rel=1e-9)
    assert calc.calculate_fatigue_life(30.0, 0.3) == pytest.approx(17.54561132796, rel=1e-9)


@pytest.mark.parametrize('curve,expected_k', [('DNV-B1', 0), ('DNV-C', .15),
                                             ('DNV-D', .20), ('DNV-F', .25)])
def test_thickness_ratio(curve, expected_k):
    # C203 (2011) Eq. (2.4.3), Table 2-1: S_eff=S*(t/25)^k.
    calc = VIVFatigueCalculator()
    base = calc.calculate_damage(150., .5, 3600, curve, True, 25.)
    thick = calc.calculate_damage(150., .5, 3600, curve, True, 50.)
    slope = 4 if curve == 'DNV-B1' else 3
    assert thick / base == pytest.approx(2 ** (slope * expected_k), abs=1e-9)
    assert thick >= base


def test_thick_member_life_matches_damage(member):
    member.wall_thickness = .05
    result = VIVFatigueCalculator().analyze_viv_fatigue(member, .3, .5, 24)
    assert result.fatigue_damage * result.fatigue_life_years == pytest.approx(
        24 / (365.25 * 24), rel=1e-12,
    )


def test_thickness_requested_without_value_fails():
    with pytest.raises(ValueError, match='thickness'):
        VIVFatigueCalculator().calculate_damage(100., .5, 3600., thickness_correction=True)


def test_curve_citation_sidecar(member):
    calc = VIVFatigueCalculator()
    result = calc.analyze_viv_fatigue(member, .3, .5, 24)
    assert isinstance(calc.citations[0], Citation)
    assert result.citations == [asdict(calc.citations[0])]
    assert result.citations[0]['revision'] == '2011-10'
    assert 'Table 2-1' in result.citations[0]['section']
    assert result.citations[0]['source_sibling'] == 'generic'


def test_missing_citation_fails_closed(tmp_path, monkeypatch):
    empty_wiki = tmp_path / 'empty'
    (empty_wiki / 'wikis').mkdir(parents=True)
    monkeypatch.setenv('LLM_WIKI_PATH', str(empty_wiki))
    with pytest.raises(CitationResolutionError, match='DNV-RP-C203'):
        VIVFatigueCalculator().calculate_damage(100., .5, 3600.)


def test_independent_pinned_frequency(member):
    # Euler-Bernoulli pinned beam; A=.03730641276 m², I=.001055071986 m⁴,
    # m=292.8553402 kg/m, added mass=201.2582794 kg/m, E=207 GPa.
    result = FrequencyCalculator().calculate_natural_frequency(member)
    assert result.frequency == pytest.approx(.41773, abs=1e-4)


@pytest.mark.parametrize("boundary,expected_hz", [
    (BoundaryCondition.PINNED_PINNED, 0.417727122751),
    (BoundaryCondition.FIXED_FIXED, 0.946940503073),
    (BoundaryCondition.TENSION_CONTROLLED, 0.449869538849),
])
def test_frequency_from_legacy_boundary(member, boundary, expected_hz):
    from digitalmodel.viv_analysis.models import BoundaryCondition as LegacyBoundary

    # I = pi*(0.5^4 - 0.45^4)/64 = 0.001055071986 m^4. With added water mass,
    # m = pi/4*(7850*(0.5^2 - 0.45^2) + 1025*0.5^2) = 494.11361955 kg/m.
    # Pinned f1 = (pi/50)^2/(2*pi)*sqrt(207e9*I/m) = 0.417727122751 Hz.
    # Under tension f1 = sqrt(1e6/m)/100. Fixed ends satisfy cosh(b)*cos(b)=1:
    # bisect the first nonzero root on [4, 5], independently of the beam table.
    tolerance = 1e-10
    if boundary == BoundaryCondition.FIXED_FIXED:
        lower, upper = 4.0, 5.0
        for _ in range(60):
            midpoint = (lower + upper) / 2
            if math.cosh(midpoint) * math.cos(midpoint) > 1:
                upper = midpoint
            else:
                lower = midpoint
        root = (lower + upper) / 2
        inertia = math.pi * (0.5**4 - 0.45**4) / 64
        mass = math.pi / 4 * (7850 * (0.5**2 - 0.45**2) + 1025 * 0.5**2)
        independent_hz = (root / 50)**2 / (2 * math.pi) * math.sqrt(207e9 * inertia / mass)
        assert independent_hz == pytest.approx(expected_hz, rel=1e-10)
        # The production root is rounded to 4.730; its frequency error is < 2e-5.
        tolerance = 2e-5
    canonical = replace(member, boundary_condition=boundary, top_tension=1e6)
    legacy = replace(canonical, boundary_condition=LegacyBoundary[boundary.name])
    calculator = FrequencyCalculator()
    result = calculator.calculate_natural_frequency(canonical)
    assert result.frequency == pytest.approx(expected_hz, rel=tolerance)
    assert calculator.calculate_natural_frequency(legacy) == result


def test_frequency_rejects_orcaflex_pinned_boundary(member):
    from digitalmodel.orcaflex.viv_screening import BoundaryCondition as OrcaFlexBoundary

    boundary = OrcaFlexBoundary.PINNED_PINNED
    assert boundary.value == "pinned_pinned"
    with pytest.raises(ValueError, match="Unsupported boundary condition"):
        FrequencyCalculator().calculate_natural_frequency(replace(member, boundary_condition=boundary))


@pytest.mark.parametrize('field', ['diameter', 'velocity', 'strouhal_number'])
@pytest.mark.parametrize('bad', [float('nan'), float('inf'), -float('inf'), -1.])
def test_shedding_rejects_invalid_inputs(field, bad):
    args = dict(diameter=.5, velocity=1., strouhal_number=.2)
    args[field] = bad
    with pytest.raises(ValueError):
        VortexSheddingAnalyzer().shedding_frequency(**args)


@pytest.mark.parametrize('field', ['diameter', 'strouhal_number'])
def test_shedding_rejects_zero_positive_quantities(field):
    args = dict(diameter=.5, velocity=1., strouhal_number=.2)
    args[field] = 0.
    with pytest.raises(ValueError):
        VortexSheddingAnalyzer().shedding_frequency(**args)


@pytest.mark.parametrize('field', ['current_velocity', 'natural_frequency', 'diameter'])
@pytest.mark.parametrize('bad', [float('nan'), float('inf'), -1.])
def test_reduced_velocity_rejects_invalid_inputs(field, bad):
    args = dict(current_velocity=1., natural_frequency=.4, diameter=.5)
    args[field] = bad
    with pytest.raises(ValueError):
        VIVScreening().reduced_velocity(**args)


@pytest.mark.parametrize('method', ['check_lock_in', 'calculate_safety_factor'])
@pytest.mark.parametrize('bad', [float('nan'), float('inf'), -1.])
def test_screening_helpers_reject_invalid_reduced_velocity(method, bad):
    with pytest.raises(ValueError):
        getattr(VIVScreening(), method)(bad)


@pytest.mark.parametrize('tension', [-1., 0., float('nan'), float('inf')])
def test_tension_screening_fails_without_status(member, tension):
    member.boundary_condition = BoundaryCondition.TENSION_CONTROLLED
    member.top_tension = tension
    with pytest.raises(ValueError, match='tension'):
        VIVScreening().screen_member(member, 1.5)


def test_nan_velocity_fails_without_status(member):
    with pytest.raises(ValueError):
        VIVScreening().screen_member(member, math.nan)


def test_zero_flow_remains_valid(member):
    result = VIVScreening().screen_member(member, 0.)
    assert result.lock_in_status == 'safe'
    assert result.shedding_frequency == 0.


@pytest.mark.parametrize('stress', [0., 100.])
def test_zero_frequency_has_no_damage_or_life_limit(stress):
    calc = VIVFatigueCalculator()
    assert calc.calculate_damage(stress, 0., 3600.) == 0.
    assert calc.calculate_fatigue_life(stress, 0.) == math.inf


def test_zero_flow_complete_fatigue(member):
    result = VIVFatigueCalculator().analyze_viv_fatigue(member, 0., 0., 24.)
    assert result.num_cycles == 0.
    assert result.fatigue_damage == 0.
    assert result.fatigue_life_years == math.inf


@pytest.mark.parametrize('frequency', [-1., math.nan, math.inf, -math.inf])
@pytest.mark.parametrize('method', ['calculate_damage', 'calculate_fatigue_life'])
def test_fatigue_rejects_invalid_frequency(method, frequency):
    args = [100., frequency]
    if method == 'calculate_damage':
        args.append(3600.)
    with pytest.raises(ValueError, match='frequency'):
        getattr(VIVFatigueCalculator(), method)(*args)


@pytest.mark.parametrize('stress', [-1., math.nan, math.inf])
@pytest.mark.parametrize('method', ['calculate_damage', 'calculate_fatigue_life'])
def test_zero_frequency_still_validates_stress(method, stress):
    args = [stress, 0.]
    if method == 'calculate_damage':
        args.append(3600.)
    with pytest.raises(ValueError, match='stress_range'):
        getattr(VIVFatigueCalculator(), method)(*args)


def test_zero_frequency_still_requires_citation(tmp_path, monkeypatch):
    empty = tmp_path / 'unprovisioned'
    (empty / 'wikis').mkdir(parents=True)
    monkeypatch.setenv('LLM_WIKI_PATH', str(empty))
    with pytest.raises(CitationResolutionError):
        VIVFatigueCalculator().calculate_damage(100., 0., 3600.)


def test_citation_validated_once_per_calculator(monkeypatch):
    from unittest.mock import Mock
    from digitalmodel.subsea.viv_analysis import fatigue

    validate = Mock(wraps=fatigue.validate_citation)
    monkeypatch.setattr(fatigue, 'validate_citation', validate)
    calc = VIVFatigueCalculator()
    expected = sum(1800. / calc.calculate_allowable_cycles(s) for s in (100., 30.))
    assert calc.cumulative_damage([100., 30.], [.5, .5], [3600., 3600.]) == pytest.approx(expected)
    calc.calculate_fatigue_life(100., .5)
    assert validate.call_count == 1
    VIVFatigueCalculator().calculate_damage(100., .5, 3600.)
    assert validate.call_count == 2


def test_failed_citation_validation_is_retried(tmp_path, monkeypatch):
    from digitalmodel.subsea.viv_analysis.sn_parameters import SN_CITATION

    base = tmp_path / 'metadata'
    (base / 'wikis').mkdir(parents=True)
    monkeypatch.setenv('LLM_WIKI_PATH', str(base))
    calc = VIVFatigueCalculator()
    with pytest.raises(CitationResolutionError):
        calc.calculate_allowable_cycles(100.)
    page = base / SN_CITATION.wiki_path
    page.parent.mkdir(parents=True)
    page.write_text('---\ncode_id: DNV-RP-C203\npublisher: DNV\nrevision: 2011-10\n---\n')
    assert calc.calculate_allowable_cycles(100.) == pytest.approx(1.46e6, rel=.01)


@pytest.mark.parametrize("top_tension,expected_bottom,stable", [
    (100.0, -44828.36, False),
    (1e6, 955071.64, True),
])
def test_stability_from_legacy_tension_boundary(member, top_tension, expected_bottom, stable):
    from digitalmodel.viv_analysis.models import BoundaryCondition as LegacyBoundary

    # Submerged weight per metre: steel pi/4*(0.5^2 - 0.45^2)*7850 = 292.855 kg/m
    # less displaced water pi/4*0.5^2*1025 = 201.258 kg/m, times 9.81 = 898.57 N/m.
    # Bottom tension over 50 m with 100 N at the top: 100 - 898.57*50 = -44,828.4 N.
    # At 1 MN top tension the same subtraction gives +955,071.6 N at the bottom.
    canonical = replace(member, boundary_condition=BoundaryCondition.TENSION_CONTROLLED, top_tension=top_tension)
    legacy = replace(canonical, boundary_condition=LegacyBoundary.TENSION_CONTROLLED)
    calculator = FrequencyCalculator()
    bottom = calculator.calculate_effective_tension(top_tension, canonical, depth=canonical.length)
    assert bottom == pytest.approx(expected_bottom, abs=0.05)
    assert calculator.check_stability(canonical) is stable
    assert calculator.check_stability(legacy) is stable


@pytest.fixture(params=["canonical", "legacy"])
def boundary_models(request):
    from digitalmodel.subsea.viv_analysis import models as canonical
    from digitalmodel.viv_analysis import models as legacy

    return canonical if request.param == "canonical" else legacy


@pytest.mark.parametrize("top_tension", [100.0, 1e6])
def test_public_screen_requires_stable_tension(member, boundary_models, top_tension):
    tension_member = replace(
        member, boundary_condition=boundary_models.BoundaryCondition.TENSION_CONTROLLED,
        top_tension=top_tension,
    )
    screen = VIVScreening()
    if top_tension == 100.0:
        with pytest.raises(ValueError, match="tension"):
            screen.screen_member(tension_member, 1.5)
    else:
        result = screen.screen_member(tension_member, 1.5)
        assert result.natural_frequency == pytest.approx(0.449869538849, rel=1e-10)
        assert result.reduced_velocity == pytest.approx(6.6685999869, rel=1e-9)
        assert result.lock_in_status == "lock-in"


@pytest.mark.parametrize("boundary", ["tension-controlled", "pinned-pinned", None])
def test_stability_rejects_unresolved_boundary(member, boundary):
    unresolved = replace(member, boundary_condition=boundary, top_tension=100.0)
    with pytest.raises(ValueError, match="Unsupported boundary condition"):
        FrequencyCalculator().check_stability(unresolved)


def test_stability_keeps_beam_boundary(member, boundary_models):
    beam = replace(member, boundary_condition=boundary_models.BoundaryCondition.PINNED_PINNED)
    assert FrequencyCalculator().check_stability(beam) is True


@pytest.mark.parametrize("factor", [None, 1.0, 1.5, 2.0])
def test_cantilever_copy_preserves_factor_origin(boundary_models, factor):
    original = boundary_models.TubularMember(
        "uniform-tube", 50.0, 0.5, 0.025, STEEL_CARBON,
        boundary_condition=boundary_models.BoundaryCondition.CANTILEVER,
        effective_length_factor=factor,
    )
    calculator = FrequencyCalculator()
    # The tabulated first root 1.875 gives 0.148797445 Hz on the physical span.
    expected = 0.148797444785 / (factor if factor is not None else 1.0)**2
    for candidate in (original, replace(original), replace(replace(original))):
        assert candidate.effective_length_factor == (2.0 if factor is None else factor)
        assert calculator.calculate_natural_frequency(candidate).frequency == pytest.approx(
            expected, rel=1e-9,
        )


def test_copied_defaults_follow_changed_boundary(member, boundary_models):
    cantilever = replace(member, boundary_condition=boundary_models.BoundaryCondition.CANTILEVER)
    pinned = replace(cantilever, boundary_condition=boundary_models.BoundaryCondition.PINNED_PINNED)
    calculator = FrequencyCalculator()
    assert cantilever.effective_length_factor == 2.0
    assert calculator.calculate_natural_frequency(cantilever).frequency == pytest.approx(
        0.148797444785, rel=1e-9,
    )
    assert pinned.effective_length_factor == 1.0
    assert calculator.calculate_natural_frequency(pinned).frequency == pytest.approx(
        0.417727122751, rel=1e-10,
    )
    explicit = replace(cantilever, effective_length_factor=2.0)
    assert calculator.calculate_natural_frequency(explicit).frequency == pytest.approx(
        0.148797444785 / 4, rel=1e-9,
    )


@pytest.mark.parametrize("factor", [None, 2.0])
def test_factor_origin_survives_model_import_change(boundary_models, factor):
    from digitalmodel.viv_analysis.models import TubularMember as LegacyMember

    original = boundary_models.TubularMember(
        "uniform-tube", 50.0, 0.5, 0.025, STEEL_CARBON,
        boundary_condition=boundary_models.BoundaryCondition.CANTILEVER,
        effective_length_factor=factor,
    )
    values = asdict(original)
    values["material"] = original.material
    target_type = LegacyMember if type(original) is TubularMember else TubularMember
    reconstructed = replace(target_type(**values))
    expected = 0.148797444785 / (1.0 if factor is None else factor)**2
    assert reconstructed.effective_length_factor == 2.0
    assert FrequencyCalculator().calculate_natural_frequency(reconstructed).frequency == pytest.approx(
        expected, rel=1e-9,
    )

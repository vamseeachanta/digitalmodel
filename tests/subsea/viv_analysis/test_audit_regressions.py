"""Independent numerical and invalid-input regressions for the VIV audit."""
from dataclasses import asdict, replace
import base64
import math
import pickle

import pytest

from digitalmodel.citations import Citation, CitationResolutionError
from digitalmodel.orcaflex.viv_screening import BoundaryCondition as OrcaFlexBoundary
from digitalmodel.subsea.viv_analysis import (
    BoundaryCondition, FrequencyCalculator, STEEL_CARBON, TubularMember,
    VIVFatigueCalculator, VIVScreening, VortexSheddingAnalyzer,
)
from digitalmodel.viv_analysis.models import BoundaryCondition as LegacyBoundary


@pytest.fixture
def member():
    return TubularMember('uniform-tube', 50.0, 0.5, 0.025, STEEL_CARBON)


@pytest.fixture
def cantilever(member):
    return TubularMember(
        member.name, member.length, member.outer_diameter, member.wall_thickness,
        member.material, boundary_condition=BoundaryCondition.CANTILEVER,
    )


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
    (BoundaryCondition.FIXED_FIXED, 0.946924189135),
    (BoundaryCondition.TENSION_CONTROLLED, 0.449869538849),
])
def test_frequency_from_legacy_boundary(member, boundary, expected_hz):
    # I = pi*(0.5^4 - 0.45^4)/64 = 0.001055071986 m^4. With added water mass,
    # m = pi/4*(7850*(0.5^2 - 0.45^2) + 1025*0.5^2) = 494.11361955 kg/m.
    # Pinned f1 = (pi/50)^2/(2*pi)*sqrt(207e9*I/m) = 0.417727122751 Hz.
    # Fixed ends use 4.730 in place of pi. Under tension f1 = sqrt(1e6/m)/100.
    canonical = replace(member, boundary_condition=boundary, top_tension=1e6)
    legacy = replace(canonical, boundary_condition=LegacyBoundary[boundary.name])
    calculator = FrequencyCalculator()
    result = calculator.calculate_natural_frequency(canonical)
    assert result.frequency == pytest.approx(expected_hz, rel=1e-10)
    assert calculator.calculate_natural_frequency(legacy) == result


@pytest.mark.parametrize("boundary", [BoundaryCondition.CANTILEVER, LegacyBoundary.CANTILEVER],
                         ids=["canonical", "legacy"])
def test_cantilever_default_factor_and_frequency_across_imports(member, boundary):
    span = replace(member, boundary_condition=boundary, effective_length_factor=None)
    calc = FrequencyCalculator()
    # I = pi*(0.5^4 - 0.45^4)/64 m^4. With Ca=1 and an empty bore,
    # m = pi/4*(7850*(0.5^2 - 0.45^2) + 1025*0.5^2) kg/m.
    # With the tabulated root, f1 = (1.875/50)^2 * sqrt(207e9*I/m)/(2*pi).
    for cantilever in (span, replace(span, top_tension=1.0)):
        assert calc.calculate_natural_frequency(cantilever).frequency == pytest.approx(
            0.148797444785, rel=1e-6,
        )
        assert cantilever.effective_length_factor is None
        assert cantilever.resolved_effective_length_factor == 2.0


# Trusted synthetic pickles generated by the actual models at 6533cc1dc,
# using protocol 4: a default cantilever (false flag) and explicit 1.9 (true flag).
# Fixed bytes allow this cross-version regression to run without Git history.
@pytest.mark.parametrize("payload,expected_factor,expected_hz", [
    (
        "gASVtAEAAAAAAACMJ2RpZ2l0YWxtb2RlbC5zdWJzZWEudml2X2FuYWx5c2lzLm1vZGVsc5SMDVR1"
        "YnVsYXJNZW1iZXKUk5QpgZR9lCiMBG5hbWWUjAx1bmlmb3JtLXR1YmWUjAZsZW5ndGiUR0BJAAAA"
        "AAAAjA5vdXRlcl9kaWFtZXRlcpRHP+AAAAAAAACMDndhbGxfdGhpY2tuZXNzlEc/mZmZmZmZmowI"
        "bWF0ZXJpYWyUaACMEk1hdGVyaWFsUHJvcGVydGllc5STlCmBlH2UKIwOeW91bmdzX21vZHVsdXOU"
        "SpgoAwCMB2RlbnNpdHmUR0C+qgAAAAAAjA5wb2lzc29uc19yYXRpb5RHP9MzMzMzMzNoBYwMQ2Fy"
        "Ym9uIFN0ZWVslHVijBJib3VuZGFyeV9jb25kaXRpb26UaACMEUJvdW5kYXJ5Q29uZGl0aW9ulJOU"
        "jApjYW50aWxldmVylIWUUpSMF2VmZmVjdGl2ZV9sZW5ndGhfZmFjdG9ylEdAAAAAAAAAAIwLdG9w"
        "X3RlbnNpb26UTowfX2N1c3RvbV9lZmZlY3RpdmVfbGVuZ3RoX2ZhY3RvcpSJdWIu",
        None, 0.148797444785,
    ),
    (
        "gASVtAEAAAAAAACMJ2RpZ2l0YWxtb2RlbC5zdWJzZWEudml2X2FuYWx5c2lzLm1vZGVsc5SMDVR1"
        "YnVsYXJNZW1iZXKUk5QpgZR9lCiMBG5hbWWUjAx1bmlmb3JtLXR1YmWUjAZsZW5ndGiUR0BJAAAA"
        "AAAAjA5vdXRlcl9kaWFtZXRlcpRHP+AAAAAAAACMDndhbGxfdGhpY2tuZXNzlEc/mZmZmZmZmowI"
        "bWF0ZXJpYWyUaACMEk1hdGVyaWFsUHJvcGVydGllc5STlCmBlH2UKIwOeW91bmdzX21vZHVsdXOU"
        "SpgoAwCMB2RlbnNpdHmUR0C+qgAAAAAAjA5wb2lzc29uc19yYXRpb5RHP9MzMzMzMzNoBYwMQ2Fy"
        "Ym9uIFN0ZWVslHVijBJib3VuZGFyeV9jb25kaXRpb26UaACMEUJvdW5kYXJ5Q29uZGl0aW9ulJOU"
        "jApjYW50aWxldmVylIWUUpSMF2VmZmVjdGl2ZV9sZW5ndGhfZmFjdG9ylEc//mZmZmZmZowLdG9w"
        "X3RlbnNpb26UTowfX2N1c3RvbV9lZmZlY3RpdmVfbGVuZ3RoX2ZhY3RvcpSIdWIu",
        1.9, 0.0412181287493,
    ),
], ids=["historical-default", "historical-explicit"])
def test_restore_historical_cantilever_pickle(payload, expected_factor, expected_hz):
    restored = pickle.loads(base64.b64decode(payload))
    assert restored.effective_length_factor == expected_factor
    assert "_custom_effective_length_factor" not in vars(restored)
    frequency = FrequencyCalculator().calculate_natural_frequency
    assert frequency(restored).frequency == pytest.approx(expected_hz, rel=1e-10)
    pinned = replace(restored, boundary_condition=BoundaryCondition.PINNED_PINNED)
    # Independent pinned results at 50 m; an explicit k scales each by 1/k^2.
    scale = 1.0 if expected_factor is None else expected_factor**2
    assert frequency(pinned).frequency == pytest.approx(0.417727122751 / scale, rel=1e-10)
    assert VIVFatigueCalculator().calculate_stress_range(
        member=pinned, viv_amplitude=0.0005,
    ) == pytest.approx(0.204300811103 / scale, rel=1e-10)
    assert replace(restored).effective_length_factor == expected_factor


@pytest.mark.parametrize("factor", [None, 1.9, 2.0])
@pytest.mark.parametrize("protocol", [0, pickle.HIGHEST_PROTOCOL])
def test_current_member_pickle_round_trip(cantilever, factor, protocol):
    original = replace(cantilever, effective_length_factor=factor)
    restored = pickle.loads(pickle.dumps(original, protocol=protocol))
    assert restored == original
    assert vars(restored) == vars(original)


@pytest.mark.parametrize("factor", [1.0, 2.0])
def test_explicit_factor_pickle_survives_boundary_change(cantilever, factor):
    # A current member stores no override flag: None is omission and a number is
    # explicit input. An explicit factor, including one equal to a boundary
    # default, survives pickling and still scales the span after a boundary
    # change. Every version from 5d3f3c9f9 to 6533cc1d stored the flag, and the
    # current format (b1fdd3ee onward) stores none; a flagless historical state
    # exists only in archived pre-root history and is not reconstructed here.
    original = replace(cantilever, effective_length_factor=factor)
    assert "_custom_effective_length_factor" not in vars(original)
    restored = pickle.loads(pickle.dumps(original))
    assert restored.effective_length_factor == factor
    pinned = replace(restored, boundary_condition=BoundaryCondition.PINNED_PINNED)
    assert FrequencyCalculator().calculate_natural_frequency(pinned).frequency == pytest.approx(
        0.417727122751 / factor**2, rel=1e-10,
    )


def test_replace_cantilever_with_pinned_frequency(member, cantilever):
    pinned = replace(cantilever, boundary_condition=BoundaryCondition.PINNED_PINNED)
    calc = FrequencyCalculator()
    # With the pinned root pi and the fixture EI and mass above, f1 scales as (pi/50)^2.
    assert calc.calculate_natural_frequency(pinned).frequency == pytest.approx(
        0.417727122751, rel=1e-10,
    )
    assert calc.calculate_natural_frequency(pinned) == calc.calculate_natural_frequency(member)


def test_replace_cantilever_with_pinned_crown_stress(member, cantilever):
    pinned = replace(cantilever, boundary_condition=BoundaryCondition.PINNED_PINNED)
    stress = VIVFatigueCalculator().calculate_stress_range
    # Fully reversed range = 2 E (D/2) A (pi/L)^2, E = 207000 MPa, A = 0.0005 m.
    assert stress(member=member, viv_amplitude=0.0005) == pytest.approx(
        0.204300811103, rel=1e-10,
    )
    assert stress(member=pinned, viv_amplitude=0.0005) == pytest.approx(
        0.204300811103, rel=1e-10,
    )


def test_replace_pinned_with_cantilever_frequency(member, cantilever):
    changed = replace(member, boundary_condition=BoundaryCondition.CANTILEVER)
    calc = FrequencyCalculator()
    # Replace the pinned root pi by 1.875, retaining L = 50 m.
    assert calc.calculate_natural_frequency(changed).frequency == pytest.approx(
        0.148797444785, rel=1e-10,
    )
    assert calc.calculate_natural_frequency(changed) == calc.calculate_natural_frequency(cantilever)
    assert changed.resolved_effective_length_factor == 2.0


@pytest.mark.parametrize("factor,expected_hz", [
    (0.5, 0.595189779140), (1.9, 0.0412181287493), (1.999999999, 0.0371993612334),
    (2.0, 0.0371993611963), (2.1, 0.0337409171848),
])
def test_explicit_cantilever_factor_scales_frequency(cantilever, factor, expected_hz):
    # f(k) = f(1)/k^2 because an explicit k multiplies the span in (1.875/L)^2.
    frequency = FrequencyCalculator().calculate_natural_frequency
    unit = frequency(replace(cantilever, effective_length_factor=1.0)).frequency
    span = replace(cantilever, effective_length_factor=factor)
    actual = frequency(span).frequency
    assert unit == pytest.approx(0.148797444785, rel=1e-10)
    assert actual == pytest.approx(expected_hz, rel=1e-10)
    assert actual == pytest.approx(unit / factor**2, rel=1e-10)
    assert span.resolved_effective_length_factor == factor


def test_explicit_cantilever_two_survives_change_to_pinned(cantilever):
    frequency = FrequencyCalculator().calculate_natural_frequency
    explicit = replace(cantilever, effective_length_factor=2.0)
    pinned = replace(explicit, boundary_condition=BoundaryCondition.PINNED_PINNED)
    # Doubling the span quarters each boundary's own fundamental frequency.
    assert frequency(explicit).frequency == pytest.approx(0.0371993611963, rel=1e-10)
    assert frequency(pinned).frequency == pytest.approx(0.417727122751 / 4, rel=1e-10)


def test_frequency_rejects_orcaflex_pinned_boundary(member):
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


@pytest.mark.parametrize("boundary", [
    "tension-controlled", None, OrcaFlexBoundary.PINNED_PINNED,
], ids=["plain-string", "none", "orcaflex-pinned"])
def test_stability_rejects_unresolved_boundary(member, boundary):
    span = replace(member, boundary_condition=boundary, top_tension=100.0)
    with pytest.raises(ValueError) as error:
        FrequencyCalculator().check_stability(span)
    assert str(error.value) == f"Unsupported boundary condition: {boundary}"


def test_stability_accepts_pinned_member(member):
    span = replace(member, boundary_condition=BoundaryCondition.PINNED_PINNED, top_tension=100.0)
    assert FrequencyCalculator().check_stability(span) is True


@pytest.mark.parametrize("top_n,bottom_n,stable", [(100.0, -44828.36, False),
                                                  (1e6, 955071.64, True)])
def test_stability_from_legacy_tension_boundary(member, top_n, bottom_n, stable):
    # Bottom tension = top tension - 50 * (292.855340 - 201.258279) * 9.81 N.
    calculator = FrequencyCalculator()
    for boundary in (BoundaryCondition.TENSION_CONTROLLED, LegacyBoundary.TENSION_CONTROLLED):
        span = replace(member, boundary_condition=boundary, top_tension=top_n)
        bottom = calculator.calculate_effective_tension(top_n, span, depth=span.length)
        assert bottom == pytest.approx(bottom_n, abs=0.05)
        assert calculator.check_stability(span) is stable

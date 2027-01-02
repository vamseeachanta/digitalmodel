"""Synthetic 300 mm pinned span."""
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span import span_cases as cases
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
from digitalmodel.subsea.pipeline.free_span.span_fatigue_damage import SpanFatigueDamage
from digitalmodel.subsea.pipeline.free_span.span_modes import SpanMode, modal_screening
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency
from digitalmodel.subsea.pipeline.free_span.span_onset_screening import SpanOnsetScreening
from digitalmodel.subsea.pipeline.free_span.span_viv_response import SpanVIVAmplitude
from digitalmodel.subsea.pipeline.free_span.wave_velocity import compute_wave_velocity
from digitalmodel.subsea.pipeline.free_span.weibull_current import extrapolate_current


def pipe(**kwargs):
    return PipeSpanInput(.30, .015, 30, **kwargs)


def case(length, layers=(), gap=.5, depth=100):
    return cases.expand_cases(
        pipes=[dict(name="steel", od_m=.30, wt_m=.015, coatings=layers)],
        span_lengths_m=[length], gaps_m=[gap], current_velocities_ms=[.8],
        water_depth_m=depth)[0]


def test_half_precision_fatigue():
    # F in seawater with CP. C203 (2011) Table 2-2 assumed pending verification.
    fatigue = SpanFatigueDamage(pipe(), np.float16(1), np.float16(100))
    # NumPy weak scalar promotion otherwise keeps the calculation in float16.
    assert type(fatigue._fn) is float
    cycles = 10**11.455 / 100**3
    assert fatigue.allowable_cycles(np.float16(100)) == pytest.approx(cycles)
    assert fatigue.damage_per_year() == pytest.approx(31557600 / cycles)
    assert fatigue.fatigue_life_years() == pytest.approx(cycles / 31557600)


def test_invalid_curve_result(monkeypatch):
    fatigue = SpanFatigueDamage(pipe(), 1, 100)
    monkeypatch.setattr(fatigue._curve, "get_allowable_cycles", lambda stress: math.inf)
    with pytest.raises(ValueError):
        fatigue.damage_per_year()


@pytest.mark.parametrize("fn,stress", [(False, 100), (1, np.bool_(False))])
def test_boolean_fatigue(fn, stress):
    with pytest.raises((TypeError, ValueError)):
        SpanFatigueDamage(pipe(), fn, stress).damage_per_year()


def test_wave_waiver_boundary():
    # Uc = 2 Uw. F105 (2006) Sec. 2.3.6 assumed pending verification.
    inp = pipe(current_velocity_ms=.6, wave_velocity_ms=.3)
    modes = [SpanMode(4, direction, 60) for direction in ("IL", "CF")]
    assert modal_screening(inp, modes).wave_fatigue_check_required


def test_coating_iterator():
    coated = case(12.5, iter([dict(name="C", thickness_m=.05, density_kgm3=3000)]))
    assert cases.coating_mass_kg_per_m(coated) == pytest.approx(
        math.pi * (.4**2 - .3**2) * 3000 / 4)
    assert not cases.evaluate_case(coated)["span_within_screen"]


def test_allowable_equality():
    limit = cases.evaluate_case(case(30))["allowable_span_m"]
    out = cases.evaluate_case(case(limit))
    assert out["fn_IL_hz"] / 1.4 == pytest.approx(.8 * 1.1 / .3 * (1 - limit / 75))
    assert not out["span_within_screen"]


def test_submerged_crown():
    with pytest.raises(ValueError, match="water_depth"):
        case(10, gap=2, depth=1)


def onset(inp, f):
    return SpanOnsetScreening(inp, f.fn_IL_hz, f.fn_CF_hz, f.m_effective_kgm)


def test_vertical_sag_with_tension():
    # PET Eq. 4.18 adds the pinned sag term (C3 = .8) at delta/D = 1
    # and Se/Pcr = .03. Zero in-line sag contribution is a model assumption.
    inp = pipe(sag_m=.30, effective_axial_force_N=9311.849, current_velocity_ms=.18)
    f = SpanNaturalFrequency(inp).compute()
    base = 9.87 / (2 * math.pi * 900) * math.sqrt(28304627 / 229.411)
    assert f.fn_IL_hz == pytest.approx(base * math.sqrt(1.03), rel=2e-6)
    assert f.fn_CF_hz == pytest.approx(base * math.sqrt(1.83), rel=2e-6)
    assert onset(inp, f).screening_flags().il_viv_onset


@pytest.mark.parametrize("response", [False, True])
def test_unresolved_waves(response):
    inp = pipe(current_velocity_ms=.2, Hs_m=4, Tp_s=10, water_depth_m=30)
    with pytest.raises(ValueError, match="wave_velocity_ms"):
        if response:
            SpanVIVAmplitude(inp, .407616, .613079, .613079, 28304627, 229.411).cf_amplitude_over_D()
        else:
            SpanOnsetScreening(inp, .613079, .613079, 229.411).screening_flags()


def test_mutable_geometry():
    inp = pipe(current_velocity_ms=.33)
    calc = SpanNaturalFrequency(inp)
    inp.seabed_gap_m, inp.span_length_m = .03, 31
    f = calc.compute()
    # Ca = .68 + 1.6 / 1.5. F105 (2006) Sec. 6.9.1 assumed pending verification.
    assert f.m_effective_kgm == pytest.approx(283.509, abs=.001)
    assert f.fn_CF_hz == pytest.approx(.516487, abs=1e-6)
    assert onset(inp, f).screening_flags().cf_viv_onset


@pytest.mark.parametrize("field,invalid", [
    ("e_modulus_pa", math.inf), ("od_m", True), ("wt_m", np.bool_(True)),
    ("steel_density_kgm3", math.nan), ("content_density_kgm3", None),
    ("water_density_kgm3", np.ma.masked_all((3, 1))),
    ("span_length_m", np.timedelta64(20, "s")), ("od_m", np.ma.masked),
    ("effective_axial_force_N", np.datetime64("2000-01-01")),
    ("effective_axial_force_N", 1j), ("concrete_stiffness_factor", "bad"),
    ("wt_m", .15), ("bc", "pinned-pinned"),
])
@pytest.mark.parametrize("interface", [
    "_bending_stiffness", "critical_compressive_load_N",
    "is_axially_stable", "require_axial_stability",
])
def test_axial_stability_rechecks_changed_pipe(interface, field, invalid):
    inp = PipeSpanInput(.30, .015, 20, effective_axial_force_N=-750000)
    beam = SpanNaturalFrequency(inp)
    assert not beam.is_axially_stable
    setattr(inp, field, invalid)
    with pytest.raises(ValueError, match=field):
        result = getattr(beam, interface)
        if callable(result):
            result()


@pytest.mark.parametrize("field,value", [
    ("concrete_stiffness_factor", 1e308), ("span_length_m", 1e-200), ("od_m", 1e100),
])
def test_axial_stability_rejects_unrepresentable_euler_load(field, value):
    inp = pipe(effective_axial_force_N=-750000)
    beam = SpanNaturalFrequency(inp)
    setattr(inp, field, value)
    with pytest.raises(ValueError, match="critical_compressive_load_N"):
        beam.require_axial_stability()


def test_axial_stability_follows_valid_length_changes():
    inp = PipeSpanInput(.30, .015, np.int32(20), effective_axial_force_N=np.int32(-750000))
    beam = SpanNaturalFrequency(inp)
    # Pinned Euler column, Pcr L² = pi² EI. The bore is .30 - 2 * .015 = .27 m.
    pcr_l2 = math.pi**3 * 207e9 * (.30**4 - .27**4) / 64
    assert beam.critical_compressive_load_N == pytest.approx(pcr_l2 / 20**2)
    assert beam.is_axially_stable is False
    inp.span_length_m = np.int32(10)
    assert beam.critical_compressive_load_N == pytest.approx(pcr_l2 / 10**2)
    assert beam.is_axially_stable is True
    beam.require_axial_stability()
    # Squaring a zero-dimensional int32 without promotion wraps to 605032704.
    inp.span_length_m = np.array(70000, dtype=np.int32)
    assert beam.critical_compressive_load_N == pytest.approx(pcr_l2 / 70000**2)
    # Scaling every length by 1000 scales I by 1000**4 and Pcr by 1000**2.
    inp.od_m, inp.wt_m = np.array(300, dtype=np.int32), np.int32(15)
    inp.span_length_m = np.int32(20000)
    assert beam.critical_compressive_load_N == pytest.approx(pcr_l2 / 20**2 * 1000**2)


def test_support_string():
    with pytest.raises(ValueError, match="bc"):
        SpanVIVAmplitude(pipe(bc="fixed-fixed"), .4, 1, 1, 28304627, 229.411).stress_from_amplitude(.1, 1)


@pytest.mark.parametrize("response", [False, True])
def test_invalid_stability(response):
    with pytest.raises(ValueError, match="Ks"):
        if response:
            SpanVIVAmplitude(pipe(), math.nan, 1, 1, 28304627, 229.411).il_amplitude_over_D()
        else:
            SpanOnsetScreening(pipe(), 1, 1, 229.411).il_onset_velocity(math.nan)


def test_reversed_exceedance():
    with pytest.raises(ValueError):
        extrapolate_current([.1, .9], [.5, 1], .01)


def test_screen_follows_changed_input():
    inp = pipe(seabed_gap_m=.5, current_velocity_ms=.8)
    screen = SpanAllowableLength(inp, 1000)
    assert not screen.meets_frequency_screens()
    inp.span_length_m, inp.seabed_gap_m = 12, 0
    # Ca(e/D = 0) = .68 + 1.6 = 2.28. F105 (2006) Sec. 6.9.1 assumed pending verification.
    m_e = (7850 * math.pi / 4 * (.3**2 - .27**2) + 900 * math.pi / 4 * .27**2
           + 2.28 * 1025 * math.pi / 4 * .3**2)
    assert m_e == pytest.approx(322.151, abs=.001)
    ei = 207e9 * math.pi / 64 * (.3**4 - .27**4)
    # Pinned C1 = 9.87 (F105 (2006) Table 6-1, assumed pending verification).
    f = 9.87 / (2 * math.pi * 12**2) * math.sqrt(ei / m_e)
    assert f / 1.4 == pytest.approx(2.30965, abs=1e-5)
    # In-line demand .8 x 1.1 / .3 x (1 - 12/75) = 2.464 Hz exceeds 2.30965 Hz.
    assert not screen.meets_frequency_screens()
    inp.span_length_m = True
    with pytest.raises(ValueError, match="span_length_m"):
        screen.meets_frequency_screens()


def test_screen_rechecks_changed_sea_state():
    inp = PipeSpanInput(.30, .015, 20, seabed_gap_m=.5, current_velocity_ms=.2)
    screen = SpanAllowableLength(inp, 1000)
    assert screen.meets_frequency_screens()
    assert not screen.wave_fatigue_check_required
    # First root of 394.122261 / L² = (Uc + Uw) * 1.1 / .3 * (1 - L/75).
    assert screen.max_span_m() == pytest.approx(29.893404)

    inp.Hs_m, inp.Tp_s, inp.water_depth_m = np.int32(4), np.int32(10), np.int32(30)
    with pytest.raises(ValueError, match="wave_velocity_ms"):
        screen.meets_frequency_screens()
    with pytest.raises(ValueError, match="wave_velocity_ms"):
        _ = screen.wave_fatigue_check_required
    with pytest.raises(ValueError, match="wave_velocity_ms"):
        screen.max_span_m()

    # Independent quadrature at z = .65 m, gamma = 1 gives M0 = .07632543616.
    inp.wave_velocity_ms = compute_wave_velocity(4, 10, 30, .5, .3).Uw_ms
    assert inp.wave_velocity_ms == pytest.approx(2 * math.sqrt(.07632543616))
    assert not screen.meets_frequency_screens()
    assert screen.wave_fatigue_check_required
    assert screen.max_span_m() == pytest.approx(13.161853)

    inp.wave_velocity_ms = np.int32(0)  # Explicit override, distinct from missing.
    assert screen.meets_frequency_screens()
    assert not screen.wave_fatigue_check_required


@pytest.mark.parametrize("field", [
    "current_velocity_ms", "wave_velocity_ms", "Hs_m", "Tp_s", "water_depth_m",
])
@pytest.mark.parametrize("invalid", [
    True, np.bool_(False), np.ma.masked, np.ma.masked_all((3, 1)), math.nan,
    math.inf, None, np.timedelta64(1, "s"), np.datetime64("2000-01-01"), 1j, "bad", -1,
])
def test_changed_flow_rejects_invalid_values(field, invalid):
    inp = pipe(current_velocity_ms=.2, wave_velocity_ms=.1, Hs_m=4, Tp_s=10, water_depth_m=30)
    screen = SpanAllowableLength(inp, 1000)
    setattr(inp, field, invalid)
    with pytest.raises((TypeError, ValueError), match=field):
        _ = screen.wave_fatigue_check_required


@pytest.mark.parametrize("field", [
    "content_density_kgm3", "coating_mass_kgm", "steel_density_kgm3",
    "water_density_kgm3", "e_modulus_pa", "wt_m",
])
def test_limits_recheck_missing_material(field):
    inp = PipeSpanInput(.30, .015, np.int32(20), current_velocity_ms=.8)
    screen = SpanAllowableLength(inp, np.int32(1000))
    # First root of 394.122261314 / L² = .8 * 1.1 / .30 * (1 - L/75).
    assert screen.max_span_m() == pytest.approx(12.720130242, abs=1e-9)
    setattr(inp, field, math.nan)
    with pytest.raises(ValueError, match=field):
        screen.max_span_m()
    with pytest.raises(ValueError, match=field):
        screen.limits()


@pytest.mark.parametrize("field,derived", [("e_modulus_pa", "EI"), ("steel_density_kgm3", "m_e")])
def test_limits_reject_overflow_before_no_flow_shortcut(field, derived):
    inp = PipeSpanInput(4., .25, 20, current_velocity_ms=0)
    screen = SpanAllowableLength(inp, 0)
    assert math.isinf(screen.max_span_m())
    # Both the steel area and its second moment exceed one in SI units.
    setattr(inp, field, 1e308)
    with pytest.raises(ValueError, match=derived):
        screen.limits()
    with pytest.raises(ValueError, match=derived):
        screen.meets_frequency_screens()


@pytest.mark.parametrize("invalid", [
    True, np.bool_(True), np.ma.masked, np.ma.masked_all((3, 1)), None,
    np.timedelta64(1, "s"), np.datetime64("2000-01-01"), 1j, "bad",
])
def test_limits_reject_non_real_input_even_with_supplied_properties(invalid):
    inp = pipe()
    screen = SpanAllowableLength(inp, 1000, EI=28e6, m_e=230)
    inp.content_density_kgm3 = invalid
    with pytest.raises(ValueError, match="content_density_kgm3"):
        screen.limits()


def test_allowable_rejects_boolean_weight():
    with pytest.raises(ValueError, match="submerged_weight_N_m"):
        SpanAllowableLength(pipe(), np.bool_(True))


@pytest.mark.parametrize("length,current,pair", [
    (80, .05, (0., .12)),  # In-line demand is negative at L > 250 D.
    (20, .8, (math.inf, 1.6)),
    (20, .8, (.1, 0.)),  # Check both modes even if in-line already fails.
])
def test_invalid_external_modes_cannot_pass(length, current, pair):
    inp = PipeSpanInput(.30, .015, length, current_velocity_ms=current)
    with pytest.raises(ValueError, match="frequencies"):
        SpanAllowableLength(inp, 1000, external_frequencies=pair).meets_frequency_screens()


@pytest.mark.parametrize("pair", [
    (), (1,), (1, 2, 3), [[1], [2]], np.ma.masked_all((2, 1)),
    np.ma.array([1., 2.], mask=[False, True]), (None, 1.), (1., math.nan),
    (-1., 2.), (2., math.inf), (True, 2.), (2., np.bool_(True)),
    (np.timedelta64(1, "s"), 1), (1, np.datetime64("2000-01-01")),
    (1j, 2.), (1., "bad"), ("1", "2"),
])
def test_external_modes_require_two_positive_reals(pair):
    with pytest.raises(ValueError, match="frequencies"):
        SpanAllowableLength(pipe(), 1000, external_frequencies=pair)


def test_external_modes_keep_the_original_pair_and_length():
    inp = PipeSpanInput(.30, .015, np.int32(20), current_velocity_ms=.8)
    modes = np.array([4, 2], dtype=np.int32)
    screen = SpanAllowableLength(inp, 1000, external_frequencies=modes)
    modes[:] = 0
    # At 20 m both modes exceed demand after division by 1.4.
    assert screen.meets_frequency_screens()
    inp.span_length_m = np.int32(40)
    # Doubling the span quarters both frequencies. Cross-flow governs at
    # 20 * sqrt((2 / 1.4) / (.8 * 1.2 / (3 * .30))).
    assert not screen.meets_frequency_screens()
    limit = 20 * math.sqrt((2 / 1.4) / (.8 * 1.2 / (3 * .30)))
    assert screen.max_span_m() == pytest.approx(limit)


def test_limits_refuse_overflow_in_stiffened_section():
    inp = pipe()
    screen = SpanAllowableLength(inp, 1000)
    inp.concrete_stiffness_factor = 1e308
    with pytest.raises(ValueError, match="EI"):
        screen.limits()
    with pytest.raises(ValueError, match="EI"):
        screen.meets_frequency_screens()


def test_limits_int32_compression_keeps_euler_limit():
    inp = pipe(current_velocity_ms=0)
    screen = SpanAllowableLength(inp, 1000)
    inp.effective_axial_force_N = np.int32(-(2**31))
    # Pinned Euler load P = pi² EI/L². Negating in int32 wraps back to -2**31.
    ei = 207e9 * math.pi / 64 * (.30**4 - .27**4)
    assert screen.max_span_m() == pytest.approx(math.pi * math.sqrt(ei / 2**31))


@pytest.mark.parametrize("length,mode", [(True, 0), (20, np.bool_(True)), (20, 0.5), (math.nan, 1)])
def test_trial_frequency_requires_a_positive_length_and_valid_mode(length, mode):
    screen = SpanAllowableLength(pipe(), 1000)
    with pytest.raises((TypeError, ValueError), match="length|mode"):
        screen._frequency(length, mode)


def test_external_scaling_cannot_return_an_infinite_frequency():
    inp = pipe()
    screen = SpanAllowableLength(inp, 1000, external_frequencies=(1e308, 1e308))
    inp.span_length_m = 15  # Scaling the 30 m modes by four would overflow.
    with pytest.raises(ValueError, match="frequency"):
        screen.meets_frequency_screens()

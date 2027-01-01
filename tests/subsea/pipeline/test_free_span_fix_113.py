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
    with pytest.raises(TypeError, match="span_length_m"):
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

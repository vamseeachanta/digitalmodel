"""Independent beam/column regressions for issue 4274, items 4 and 5.

Coefficients follow integration of EI*y''''=w and the Euler-column boundary
conditions, as derived in the accompanying external FIX-NOTE.md.
"""
from dataclasses import replace
import math

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.models import BoundaryConditionF105 as BC, PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency
from digitalmodel.subsea.pipeline.free_span.span_onset_screening import SpanOnsetScreening
from digitalmodel.subsea.pipeline.free_span.span_viv_response import SpanVIVAmplitude


def pipe(**kwargs):
    return replace(PipeSpanInput(0.2731, 0.0127, 34.0), **kwargs)


def stiffness(inp):
    return inp.e_modulus_pa * math.pi / 64 * (inp.od_m**4 - (inp.od_m - 2 * inp.wt_m)**4)


def euler_root(bc):
    if bc == BC.PINNED_PINNED:
        return math.pi
    if bc == BC.FIXED_FIXED:
        return 2 * math.pi
    # Independent Newton solution of tan(q)=q; production will use bisection.
    q = 4.5
    for _ in range(8):
        q -= (math.sin(q) - q * math.cos(q)) / (q * math.sin(q))
    return q


@pytest.mark.parametrize("bc", list(BC))
def test_item4_static_deflection_closed_form(bc):
    inp = pipe(bc=bc, current_velocity_ms=0)
    length = SpanAllowableLength(inp, 850).expected_scour_span_m()
    if bc == BC.PINNED_PINNED:
        coefficient = 5 / 384
    elif bc == BC.FIXED_FIXED:
        coefficient = 1 / 384
    else:
        t = 0.5  # midspan, as for the symmetric end conditions
        coefficient = t**4 / 24 - 5 * t**3 / 48 + t**2 / 16
    # DNV-RP-F105 (2006) Sec. 2.2.2: the deflection of the expected scour span is one diameter.
    assert coefficient * 850 * length**4 / stiffness(inp) == pytest.approx(inp.od_m)


def test_item4_zero_weight_has_no_static_limit():
    still = SpanAllowableLength(pipe(current_velocity_ms=0), 0)
    assert math.isinf(still.max_span_m())
    assert still.limits().criterion.startswith("none")
    assert math.isinf(still.expected_scour_span_m())


@pytest.mark.parametrize("wave", [{"wave_velocity_ms": 1.0},
                                  {"Hs_m": 4.0, "Tp_s": 10.0, "water_depth_m": 30.0}])
def test_item4_wave_only_span_is_limited_and_flagged(wave):
    inp = pipe(current_velocity_ms=0, **wave)
    if inp.wave_velocity_ms is None:
        with pytest.raises(ValueError, match="No allowable span"):
            SpanAllowableLength(inp, 850)
        inp = FreespanVIVFatigue(inp).resolved_input()
    calculator = SpanAllowableLength(inp, 850)
    current_only = replace(inp, current_velocity_ms=inp.wave_velocity_ms, wave_velocity_ms=0,
                           Hs_m=None, Tp_s=None, water_depth_m=None)
    assert calculator.max_span_m() == SpanAllowableLength(current_only, 850).max_span_m()
    assert calculator.wave_fatigue_check_required is True


@pytest.mark.parametrize("bc", list(BC))
def test_item5_compression_limits_the_allowable_span(bc):
    inp = pipe(bc=bc, current_velocity_ms=0, effective_axial_force_N=-200e3)
    limit = SpanAllowableLength(inp, 0).max_span_m()
    assert limit == pytest.approx(euler_root(bc) * math.sqrt(stiffness(inp) / 200e3))
    SpanNaturalFrequency(replace(inp, span_length_m=limit)).require_axial_stability()
    tension = replace(inp, effective_axial_force_N=200e3)
    assert math.isinf(SpanAllowableLength(tension, 0).max_span_m())


def test_item5_rectification_supports_a_buckling_span(tmp_path):
    """34 m pinned under 200 kN exceeds its Euler load of about 156 kN."""
    from digitalmodel.subsea.pipeline.span_rectification import router

    cfg = {"_config_dir_path": str(tmp_path), "span_rectification": {
        "pipe_span": {"od_m": 0.2731, "wt_m": 0.0127, "span_length_m": 34.0,
                      "current_velocity_ms": 0.0, "effective_axial_force_N": -200e3,
                      "bc": "pinned-pinned", "environment": "seawater_cp"},
        "submerged_weight_N_m": 0.0}}
    result = router(cfg)["span_rectification"]["result"]
    assert result["screening_status"] == "fail"
    assert result["n_supports"] == 1


@pytest.mark.parametrize("bc", list(BC))
@pytest.mark.parametrize("fraction", [-0.75, 0.0, 1.0])
def test_item5_axial_factor_support_specific(bc, fraction):
    inp = pipe(bc=bc)
    pcr = euler_root(bc)**2 * stiffness(inp) / inp.span_length_m**2
    unloaded = SpanNaturalFrequency(inp).compute()
    loaded = SpanNaturalFrequency(replace(inp, effective_axial_force_N=fraction * pcr)).compute()
    assert loaded.fn_IL_hz / unloaded.fn_IL_hz == pytest.approx(math.sqrt(1 + fraction))
    assert loaded.fn_CF_hz / unloaded.fn_CF_hz == pytest.approx(math.sqrt(1 + fraction))


@pytest.mark.parametrize("bc", list(BC))
@pytest.mark.parametrize("factor", [1.0, 1.01, 2.0])
def test_item5_instability_rejected_before_screening(bc, factor):
    inp = pipe(bc=bc)
    # Small roundoff allowance for independently solved mixed-support root.
    pcr = euler_root(bc)**2 * stiffness(inp) / inp.span_length_m**2
    with pytest.raises(ValueError, match="effective_axial_force_N.*stability"):
        FreespanVIVFatigue(replace(inp, effective_axial_force_N=-pcr * factor)).assess()


@pytest.mark.parametrize("bc", list(BC))
def test_item5_just_below_critical_load_remains_positive(bc):
    inp = pipe(bc=bc)
    pcr = euler_root(bc)**2 * stiffness(inp) / inp.span_length_m**2
    result = SpanNaturalFrequency(replace(inp, effective_axial_force_N=-pcr * (1 - 1e-9))).compute()
    assert 0 < result.fn_IL_hz < 1e-3


@pytest.mark.parametrize("bc", list(BC))
@pytest.mark.parametrize("factor", [0.999999999, 1.0, 1.01, 2.0])
def test_item5_buckled_span_has_no_frequency(bc, factor):
    inp = pipe(bc=bc)
    unloaded = SpanNaturalFrequency(inp)
    pcr = unloaded.critical_compressive_load_N
    assert pcr == pytest.approx(euler_root(bc)**2 * stiffness(inp) / inp.span_length_m**2)
    calc = SpanNaturalFrequency(replace(inp, effective_axial_force_N=-factor * pcr))
    assert calc.is_axially_stable is (factor < 1.0)
    if factor >= 1.0:
        for frequency in (calc.fn_IL, calc.fn_CF, calc.compute):
            with pytest.raises(ValueError, match="axial stability limit"):
                frequency()
    else:
        result = calc.compute()
        assert result.fn_IL_hz > 0.0
        assert result.fn_CF_hz > 0.0


@pytest.mark.parametrize("bc", list(BC))
@pytest.mark.parametrize("factor", [1.0, 1.01])
@pytest.mark.parametrize("current", [0.0, 0.8])
def test_item5_all_frequency_divisors_reject_instability_first(bc, factor, current):
    inp = pipe(bc=bc, current_velocity_ms=current)
    pcr = SpanNaturalFrequency(inp).critical_compressive_load_N
    inp = replace(inp, effective_axial_force_N=-factor * pcr)
    # Positive supplied frequencies must not conceal an unstable axial state.
    for fn in (0.0, 0.5):
        amplitude = SpanVIVAmplitude(inp, 0.4, fn, fn, stiffness(inp), 200)
        for action in (
            lambda: SpanOnsetScreening(inp, fn, fn, 200).screening_flags(),
            amplitude.il_amplitude_over_D,
            amplitude.cf_amplitude_over_D,
            lambda: amplitude._Ur(fn),
            lambda: FreespanVIVFatigue(inp).assess(),
        ):
            with pytest.raises(ValueError, match="effective_axial_force_N.*stability") as error:
                action()
            assert str(inp.effective_axial_force_N) in str(error.value)
            assert str(pcr) in str(error.value)


@pytest.mark.parametrize("bc", list(BC))
def test_item5_direct_onset_division_rechecks_stability(bc):
    inp = pipe(bc=bc)
    screening = SpanOnsetScreening(inp, 0.5, 0.5, 200)
    inp.effective_axial_force_N = -SpanNaturalFrequency(inp).critical_compressive_load_N
    with pytest.raises(ValueError, match="effective_axial_force_N.*stability"):
        screening._reduced_velocity(0.5)


@pytest.mark.parametrize("name", ["fn_IL", "fn_CF", "m_e"])
@pytest.mark.parametrize("value", [0, -1, math.nan, math.inf, -math.inf, "", None])
def test_item5_screening_rejects_invalid_inputs(name, value):
    args = dict(fn_IL=0.5, fn_CF=0.5, m_e=200)
    args[name] = value
    with pytest.raises(ValueError, match=name):
        SpanOnsetScreening(pipe(), **args).screening_flags()


def test_item5_zero_current_screening_and_direct_frequency_guard():
    scr = SpanOnsetScreening(pipe(current_velocity_ms=0), 0.5, 0.5, 200)
    flags = scr.screening_flags()
    assert flags.Ur_IL == flags.Ur_CF == 0
    for value in (0, -1, math.nan, math.inf, "", None):
        with pytest.raises(ValueError, match="fn"):
            scr._reduced_velocity(value)


@pytest.mark.parametrize("name", ["submerged_weight_N_m", "EI", "m_e"])
@pytest.mark.parametrize("value", [-1, math.nan, math.inf, -math.inf, ""])
def test_item4_invalid_allowable_inputs(name, value):
    kwargs = dict(submerged_weight_N_m=850, EI=1e7, m_e=200)
    kwargs[name] = value
    with pytest.raises(ValueError, match=name):
        SpanAllowableLength(pipe(), **kwargs).max_span_m()


@pytest.mark.parametrize("name", ["EI", "m_e"])
def test_item4_zero_stiffness_or_mass_rejected(name):
    with pytest.raises(ValueError, match=name):
        SpanAllowableLength(pipe(), 850, **{name: 0}).max_span_m()


@pytest.mark.parametrize("name", ["od_m", "wt_m", "span_length_m", "e_modulus_pa",
                                  "steel_density_kgm3", "water_density_kgm3",
                                  "gamma_k", "gamma_on_IL", "gamma_on_CF", "gamma_IL", "gamma_CF"])
@pytest.mark.parametrize("value", [0, -1, math.nan, math.inf, ""])
def test_changed_calculators_reject_invalid_positive_fields(name, value):
    inp = pipe(**{name: value})
    for calculate in (lambda: SpanNaturalFrequency(inp).compute(),
                      lambda: SpanAllowableLength(inp, 850).max_span_m(),
                      lambda: SpanOnsetScreening(inp, 0.5, 0.5, 200).screening_flags()):
        with pytest.raises(ValueError, match=name):
            calculate()


@pytest.mark.parametrize("name", ["content_density_kgm3", "current_velocity_ms", "wave_velocity_ms",
                                  "seabed_gap_m", "sag_m", "structural_damping", "hydrodynamic_damping"])
@pytest.mark.parametrize("value", [-1, math.nan, math.inf, ""])
def test_changed_calculators_reject_invalid_nonnegative_fields(name, value):
    inp = pipe(**{name: value})
    for calculate in (lambda: SpanNaturalFrequency(inp).compute(),
                      lambda: SpanAllowableLength(inp, 850).max_span_m(),
                      lambda: SpanOnsetScreening(inp, 0.5, 0.5, 200).screening_flags()):
        with pytest.raises(ValueError, match=name):
            calculate()


@pytest.mark.parametrize("name", ["content_density_kgm3", "current_velocity_ms", "wave_velocity_ms",
                                  "seabed_gap_m", "sag_m", "structural_damping", "hydrodynamic_damping"])
def test_zero_nonnegative_fields_are_supported(name):
    inp = pipe(**{name: 0})
    freq = SpanNaturalFrequency(inp).compute()
    assert freq.fn_IL_hz > 0
    assert SpanAllowableLength(inp, 850).max_span_m() > 0
    assert SpanOnsetScreening(inp, freq.fn_IL_hz, freq.fn_CF_hz, freq.m_effective_kgm).screening_flags().Ur_IL >= 0


@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, "", None])
def test_item5_nonfinite_axial_force_rejected(value):
    with pytest.raises(ValueError, match="effective_axial_force_N"):
        SpanNaturalFrequency(pipe(effective_axial_force_N=value)).compute()


@pytest.mark.parametrize("kwargs, name", [({"wt_m": 0.2731 / 2}, "wt_m"),
                                          ({"wt_m": 0.3}, "wt_m"),
                                          ({"bc": ""}, "bc"), ({"bc": None}, "bc")])
def test_geometry_and_support_boundaries(kwargs, name):
    for calculate in (lambda: SpanNaturalFrequency(pipe(**kwargs)).compute(),
                      lambda: SpanAllowableLength(pipe(**kwargs), 850).max_span_m()):
        with pytest.raises(ValueError, match=name):
            calculate()


@pytest.mark.parametrize("ce", [-1, math.nan, math.inf, "", None])
def test_item5_internal_sag_factor_rejects_invalid_values(ce):
    with pytest.raises(ValueError, match="ce"):
        SpanNaturalFrequency(pipe())._fn(ce)


def test_item5_zero_sag_factor_is_unloaded_frequency():
    calc = SpanNaturalFrequency(pipe(sag_m=0.1))
    expected = 9.87 / (2 * math.pi * 34**2) * math.sqrt(stiffness(pipe()) / calc.compute().m_effective_kgm)
    assert calc._fn(0) == pytest.approx(expected)


@pytest.mark.parametrize("inp", [None, "", [], 0, -1, math.nan, math.inf])
def test_empty_or_invalid_pipe_input_rejected(inp):
    for calculate in (lambda: SpanNaturalFrequency(inp).compute(),
                      lambda: SpanAllowableLength(inp, 850).max_span_m(),
                      lambda: SpanOnsetScreening(inp, 0.5, 0.5, 200).screening_flags()):
        with pytest.raises(ValueError, match="inp"):
            calculate()

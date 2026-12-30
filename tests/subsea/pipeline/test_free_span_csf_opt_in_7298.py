"""CSF applied as an opt-in, DNV-RP-F105 (February 2006) Sec. 6.7.2 and 6.7.5 (#7298).

Sec. 6.7.2: f1 ~ C1 sqrt(1 + CSF) sqrt(EI / (me Leff^4) (1 + Seff/Pcr + C3 (d/D)^2)),
with Pcr = (1 + CSF) C2 pi^2 EI / Leff^2. Sec. 6.7.5: A = C4 (1 + CSF) D (Ds - t) E / Leff^2.
The default CSF = 0 keeps the bare-steel results (Sec. 6.2.3).
"""
import dataclasses
import math

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency
from digitalmodel.subsea.pipeline.free_span.span_viv_response import SpanVIVAmplitude

CSF = 0.25  # generic caller input, not a computed coating value

BASE = PipeSpanInput(od_m=0.3239, wt_m=0.0159, span_length_m=30.0,
                     bc=BoundaryConditionF105.PINNED_PINNED, current_velocity_ms=0.6)


def _with(**kw):
    return dataclasses.replace(BASE, **kw)


def test_default_is_zero_and_unchanged():
    assert BASE.concrete_stiffness_factor == 0.0
    explicit = SpanNaturalFrequency(_with(concrete_stiffness_factor=0.0)).compute()
    default = SpanNaturalFrequency(BASE).compute()
    assert explicit == default


def test_frequency_scales_by_root_one_plus_csf_without_axial_force():
    bare = SpanNaturalFrequency(BASE).compute()
    stiff = SpanNaturalFrequency(_with(concrete_stiffness_factor=CSF)).compute()
    assert stiff.fn_IL_hz / bare.fn_IL_hz == pytest.approx(math.sqrt(1 + CSF), rel=1e-12)
    assert stiff.fn_CF_hz / bare.fn_CF_hz == pytest.approx(math.sqrt(1 + CSF), rel=1e-12)
    # EI stays the steel value: Sec. 6.7.2 lists E and I for steel.
    assert stiff.EI_Nm2 == bare.EI_Nm2


def test_critical_load_scales_by_one_plus_csf():
    bare = SpanNaturalFrequency(BASE).critical_compressive_load_N
    stiff = SpanNaturalFrequency(_with(concrete_stiffness_factor=CSF)).critical_compressive_load_N
    assert stiff / bare == pytest.approx(1 + CSF, rel=1e-12)


def test_frequency_under_compression_by_hand():
    pcr_bare = SpanNaturalFrequency(BASE).critical_compressive_load_N
    se = -0.5 * pcr_bare
    bare = SpanNaturalFrequency(_with(effective_axial_force_N=se)).fn_IL()
    stiff = SpanNaturalFrequency(
        _with(effective_axial_force_N=se, concrete_stiffness_factor=CSF)).fn_IL()
    # sqrt(1.25) sqrt(1 - 0.5/1.25) / sqrt(1 - 0.5)
    expected = math.sqrt(1 + CSF) * math.sqrt(1 - 0.5 / (1 + CSF)) / math.sqrt(0.5)
    assert stiff / bare == pytest.approx(expected, rel=1e-12)


def test_compression_beyond_bare_euler_load_is_stable_with_csf():
    pcr_bare = SpanNaturalFrequency(BASE).critical_compressive_load_N
    se = -1.1 * pcr_bare
    with pytest.raises(ValueError):
        SpanNaturalFrequency(_with(effective_axial_force_N=se)).fn_IL()
    assert SpanNaturalFrequency(
        _with(effective_axial_force_N=se, concrete_stiffness_factor=CSF)).fn_IL() > 0.0


def test_stress_amplitude_scales_by_one_plus_csf():
    def stress(inp):
        freq = SpanNaturalFrequency(inp).compute()
        amp = SpanVIVAmplitude(inp, Ks=0.5, fn_IL=freq.fn_IL_hz, fn_CF=freq.fn_CF_hz,
                               EI=freq.EI_Nm2, m_e=freq.m_effective_kgm)
        return amp.stress_from_amplitude(0.1, freq.fn_IL_hz, mode="IL")

    assert stress(BASE) == pytest.approx(22.623845, abs=1e-6)
    ratio = stress(_with(concrete_stiffness_factor=CSF)) / stress(BASE)
    assert ratio == pytest.approx(1 + CSF, rel=1e-12)


def test_allowable_length_uses_csf():
    se = -2.0e5
    bare = SpanAllowableLength(_with(effective_axial_force_N=se), 1500)
    stiff = SpanAllowableLength(_with(effective_axial_force_N=se, concrete_stiffness_factor=CSF),
                                1500)
    assert stiff.limits().axial_m / bare.limits().axial_m == pytest.approx(
        math.sqrt(1 + CSF), rel=1e-9)
    # The screen frequency agrees with SpanNaturalFrequency at the span length (no sag).
    inp = _with(effective_axial_force_N=se, concrete_stiffness_factor=CSF)
    assert stiff._frequency(inp.span_length_m, 0) == pytest.approx(
        SpanNaturalFrequency(inp).fn_IL(), rel=1e-12)


@pytest.mark.parametrize("value", [-0.1, math.nan, math.inf])
def test_invalid_csf_rejected(value):
    with pytest.raises(ValueError, match="concrete_stiffness_factor"):
        SpanNaturalFrequency(_with(concrete_stiffness_factor=value))


def test_facade_runs_with_csf():
    result = FreespanVIVFatigue(_with(concrete_stiffness_factor=CSF)).assess()
    bare = FreespanVIVFatigue(BASE).assess()
    assert result.fn_IL_hz / bare.fn_IL_hz == pytest.approx(math.sqrt(1 + CSF), rel=1e-12)


@pytest.mark.parametrize("csf", [-0.1, -1, math.nan, math.inf, None, True, False])
@pytest.mark.parametrize("amplitude", [0, 0.1])
def test_direct_stress_checks_csf_before_zero_return(csf, amplitude):
    amp = SpanVIVAmplitude(_with(concrete_stiffness_factor=csf), 0.5, 1.0, 1.0,
                           37864772.21769765, 265.54016536)
    with pytest.raises(ValueError, match="concrete_stiffness_factor"):
        amp.stress_from_amplitude(amplitude, 1.0)

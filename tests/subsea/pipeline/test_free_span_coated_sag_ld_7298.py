"""Sag ratio and in-line L/D factor take the coated diameter (#7298).

DNV-RP-F105 (February 2006):
- Sec. 1.14, p. 11: D is the pipe outer diameter including any coating; Ds is
  the outer steel diameter.
- Sec. 2.3.3, p. 15: the in-line screen factor (1 - (L/D)/250) with D the
  outer pipe diameter including coating.
- Sec. 6.7.2, p. 32: the sag term (delta/D), D the outer diameter of pipe,
  while I is stated for steel.
Sec. 6.7.1 states its applicability limit as L/Ds < 140 with the steel
diameter, so the standard separates the two where it means the steel one.
Inputs are caller examples, not catalogue values.
"""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import (
    _in_line_demand,
)
from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
    _CE_CF,
    _CE_IL,
    SpanNaturalFrequency,
)

OD, WT, D_OUT = 0.3239, 0.0159, 0.4249


def _inp(**kw):
    base = dict(od_m=OD, wt_m=WT, span_length_m=30.0, hydrodynamic_od_m=D_OUT,
                coating_mass_kgm=120.0, current_velocity_ms=0.5)
    base.update(kw)
    return PipeSpanInput(**base)


def test_sag_ratio_uses_the_coated_diameter():
    sag = 0.3
    flat = SpanNaturalFrequency(_inp(sag_m=0.0))
    sagged = SpanNaturalFrequency(_inp(sag_m=sag))
    bc = flat._inp.bc
    for name, ce in (("fn_IL", _CE_IL[bc]), ("fn_CF", _CE_CF[bc])):
        ratio = getattr(sagged, name)() / getattr(flat, name)()
        assert ratio == pytest.approx(math.sqrt(1 + ce * (sag / D_OUT) ** 2), rel=1e-12)


def test_bare_pipe_sag_ratio_unchanged():
    sag = 0.3
    flat = SpanNaturalFrequency(_inp(sag_m=0.0, hydrodynamic_od_m=None))
    sagged = SpanNaturalFrequency(_inp(sag_m=sag, hydrodynamic_od_m=None))
    ce = _CE_CF[flat._inp.bc]
    assert sagged.fn_CF() / flat.fn_CF() == pytest.approx(
        math.sqrt(1 + ce * (sag / OD) ** 2), rel=1e-12)


def test_in_line_screen_l_over_d_uses_the_coated_diameter():
    inp = _inp()
    modes = [{"direction": "IL", "frequency_hz": 2.0, "unit_stress_mpa": 1.0},
             {"direction": "CF", "frequency_hz": 2.0, "unit_stress_mpa": 1.0}]
    result = modal_screening(inp, modes)
    expected = inp.gamma_IL * _in_line_demand(inp, inp.current_velocity_ms) * (
        1 - (inp.span_length_m / D_OUT) / 250)
    assert result.in_line_required_hz == pytest.approx(expected, rel=1e-12)



def test_allowable_in_line_span_root_uses_250_coated_diameters():
    from digitalmodel.subsea.pipeline.free_span.span_allowable_length import (
        SpanAllowableLength,
    )
    inp = _inp(current_velocity_ms=1.0)
    screen = SpanAllowableLength(inp, 0.0)
    length = screen._L_max_in_line()
    assert math.isfinite(length)
    demand = _in_line_demand(inp, inp.current_velocity_ms)
    margin = screen._frequency(length, 0) / inp.gamma_IL - demand * (
        1 - length / (250 * D_OUT))
    assert abs(margin) < 1e-6 * demand

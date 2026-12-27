"""Expected scour span with axial force (#7298).

Attributions to DNV-RP-F105 (February 2006) are assumed pending verification.
The model uses a one-diameter criterion (Sec. 2.2.2) and axial multiplier
(Sec. 6.7.7) in the deflection

    delta = C6 q L^4 / (EI (1 + CSF)) x 1 / (1 + Seff / Pcr),

with Pcr = (1 + CSF) C2 pi^2 EI / L^2 (Sec. 6.7.2). For positive submerged
weight, tension lengthens the span and compression shortens it. The
comparators below evaluate that deflection directly, without the module's root.
Seff and CSF are generic caller inputs.
"""
import dataclasses
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105 as BC,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength

W_SUB = 850.0  # submerged weight [N/m], synthetic
BASE = PipeSpanInput(od_m=0.3239, wt_m=0.0159, span_length_m=30.0, current_velocity_ms=0.0)
# Euler factor C2 pi^2 per end condition; fixed-pinned root of tan(q) = q.
_Q_FP = 4.493409457909064
EULER = {BC.PINNED_PINNED: math.pi**2, BC.FIXED_FIXED: 4 * math.pi**2, BC.FIXED_PINNED: _Q_FP**2}
COEFF = {BC.PINNED_PINNED: 5 / 384, BC.FIXED_FIXED: 1 / 384}


def _ei(inp):
    return inp.e_modulus_pa * math.pi / 64 * (inp.od_m**4 - (inp.od_m - 2 * inp.wt_m) ** 4)


def _deflection(inp, length):
    stiffness = _ei(inp) * (1 + inp.concrete_stiffness_factor)
    pcr = EULER[inp.bc] * stiffness / length**2
    return COEFF[inp.bc] * W_SUB * length**4 / stiffness / (1 + inp.effective_axial_force_N / pcr)


@pytest.mark.parametrize("bc", [BC.PINNED_PINNED, BC.FIXED_FIXED])
@pytest.mark.parametrize("seff", [-150e3, -50e3, 100e3, 400e3])
@pytest.mark.parametrize("csf", [0.0, 0.25])
def test_deflection_with_axial_term_equals_od(bc, seff, csf):
    inp = dataclasses.replace(BASE, bc=bc, effective_axial_force_N=seff, concrete_stiffness_factor=csf)
    length = SpanAllowableLength(inp, W_SUB).expected_scour_span_m()
    assert _deflection(inp, length) == pytest.approx(inp.od_m, rel=1e-10)


@pytest.mark.parametrize("bc", list(BC))
def test_tension_lengthens_and_compression_shortens(bc):
    def span(seff):
        inp = dataclasses.replace(BASE, bc=bc, effective_axial_force_N=seff)
        return SpanAllowableLength(inp, W_SUB).expected_scour_span_m()

    assert span(-100e3) < span(0.0) < span(100e3)


@pytest.mark.parametrize("bc", list(BC))
def test_compressed_span_stays_below_euler_length(bc):
    inp = dataclasses.replace(BASE, bc=bc, effective_axial_force_N=-150e3)
    length = SpanAllowableLength(inp, W_SUB).expected_scour_span_m()
    assert length < math.sqrt(EULER[bc] * _ei(inp) / 150e3)


def test_scour_clause_attributions_are_assumed():
    doc = SpanAllowableLength.expected_scour_span_m.__doc__
    for source in (doc, __doc__):
        assert "assumed" in source.lower()
        assert all(section in source for section in ("2.2.2", "6.7.7", "6.7.2"))


def test_zero_weight_has_no_deflection_root_but_axial_limit_remains():
    inp = dataclasses.replace(BASE, bc=BC.PINNED_PINNED, effective_axial_force_N=-150e3)
    span = SpanAllowableLength(inp, 0.0)
    assert span.expected_scour_span_m() == math.inf
    assert span.limits().axial_m == pytest.approx(49.913947, abs=1e-6)
    assert "positive submerged weight" in span.expected_scour_span_m.__doc__


def test_pinned_tension_spot_value():
    # x = L^2 solves a x^2 - D b x - D = 0, a = C6 q / EI, b = Seff / (pi^2 EI).
    inp = dataclasses.replace(BASE, effective_axial_force_N=100e3)
    ei = _ei(inp)
    a, b, d = 5 / 384 * W_SUB / ei, 100e3 / (math.pi**2 * ei), inp.od_m
    x = (d * b + math.sqrt((d * b) ** 2 + 4 * a * d)) / (2 * a)
    assert SpanAllowableLength(inp, W_SUB).expected_scour_span_m() == pytest.approx(math.sqrt(x), rel=1e-12)

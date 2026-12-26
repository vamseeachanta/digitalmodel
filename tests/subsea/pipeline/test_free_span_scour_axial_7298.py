"""Expected scour span with the Sec. 6.7.7 axial-force term (#7298).

DNV-RP-F105 (February 2006) Sec. 2.2.2: without better data the expected
maximum scour span is the length whose static mid-span deflection is one outer
diameter. Sec. 6.7.7 writes that deflection as

    delta = C6 q L^4 / (EI (1 + CSF)) x 1 / (1 + Seff / Pcr),

with Pcr = (1 + CSF) C2 pi^2 EI / L^2 (Sec. 6.7.2). Tension (Seff > 0) shortens
the deflection and lengthens the span; compression does the opposite. The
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


def test_pinned_tension_spot_value():
    # x = L^2 solves a x^2 - D b x - D = 0, a = C6 q / EI, b = Seff / (pi^2 EI).
    inp = dataclasses.replace(BASE, effective_axial_force_N=100e3)
    ei = _ei(inp)
    a, b, d = 5 / 384 * W_SUB / ei, 100e3 / (math.pi**2 * ei), inp.od_m
    x = (d * b + math.sqrt((d * b) ** 2 + 4 * a * d)) / (2 * a)
    assert SpanAllowableLength(inp, W_SUB).expected_scour_span_m() == pytest.approx(math.sqrt(x), rel=1e-12)

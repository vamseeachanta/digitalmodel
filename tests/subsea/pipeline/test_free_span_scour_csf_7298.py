"""Expected scour span with the concrete stiffness factor (#7298).

DNV-RP-F105 (February 2006) Sec. 2.2.2: without better data the expected
maximum scour span is the length whose static mid-span deflection is one outer
diameter. Sec. 6.7.7 writes that deflection with the stiffness EI (1 + CSF):
delta = C6 q L^4 / (EI (1 + CSF)), so the length scales by (1 + CSF)^(1/4).
The axial-force term of Sec. 6.7.7 is outside this slice (Seff = 0 here).
CSF = 0.25 is a generic caller input, not a computed coating value.
"""
import dataclasses
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105 as BC,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength

CSF = 0.25
W_SUB = 850.0  # submerged weight [N/m], synthetic
BASE = PipeSpanInput(od_m=0.3239, wt_m=0.0159, span_length_m=30.0, current_velocity_ms=0.0)


def _ei(inp):
    return inp.e_modulus_pa * math.pi / 64 * (inp.od_m**4 - (inp.od_m - 2 * inp.wt_m) ** 4)


@pytest.mark.parametrize("bc", list(BC))
def test_scour_span_scales_by_fourth_root_of_one_plus_csf(bc):
    bare = SpanAllowableLength(dataclasses.replace(BASE, bc=bc), W_SUB).expected_scour_span_m()
    stiff = SpanAllowableLength(
        dataclasses.replace(BASE, bc=bc, concrete_stiffness_factor=CSF), W_SUB
    ).expected_scour_span_m()
    assert stiff / bare == pytest.approx((1 + CSF) ** 0.25, rel=1e-12)


def test_pinned_deflection_equals_od_with_stiffened_ei():
    inp = dataclasses.replace(BASE, bc=BC.PINNED_PINNED, concrete_stiffness_factor=CSF)
    length = SpanAllowableLength(inp, W_SUB).expected_scour_span_m()
    # Simply supported beam under uniform load: 5 q L^4 / (384 EI (1 + CSF)).
    assert 5 / 384 * W_SUB * length**4 / (_ei(inp) * (1 + CSF)) == pytest.approx(inp.od_m, rel=1e-12)


def test_supplied_ei_is_also_stiffened():
    inp = dataclasses.replace(BASE, concrete_stiffness_factor=CSF)
    ei = 2.0e7
    length = SpanAllowableLength(inp, W_SUB, EI=ei).expected_scour_span_m()
    assert length == pytest.approx((ei * (1 + CSF) * inp.od_m / (5 / 384 * W_SUB)) ** 0.25, rel=1e-12)


def test_zero_csf_unchanged():
    inp = dataclasses.replace(BASE, bc=BC.FIXED_FIXED)
    length = SpanAllowableLength(inp, W_SUB).expected_scour_span_m()
    assert length == pytest.approx((_ei(inp) * inp.od_m / (W_SUB / 384)) ** 0.25, rel=1e-12)


def test_coated_scour_span_documents_the_steel_diameter_assumption():
    inp = dataclasses.replace(BASE, hydrodynamic_od_m=0.4249, coating_mass_kgm=120.0)
    length = SpanAllowableLength(inp, W_SUB).expected_scour_span_m()
    assert 5 / 384 * W_SUB * length**4 / _ei(inp) == pytest.approx(inp.od_m)
    note = SpanAllowableLength.expected_scour_span_m.__doc__
    assert "Sec. 2.2.2" in note and "assumes the steel outer diameter" in note

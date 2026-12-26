"""#5795: VIV stress range per DNV-RP-F105 (Feb 2006) Sec 6.7 Eq 6.9, Table 6-1.

S = 2 x C4 D (D - t) E / L**2 x A/D with CSF = 0 and psi = gamma_s = 1.
Inputs (benchmarks/pipeline/cases.yaml f105-unit-stress-*): D 0.3239 m,
t 0.0159 m, L 40 m, E 207 GPa, A/D 0.5.
Before the fix: pinned-pinned 66.98 MPa (D**2), fixed-fixed 154.05 MPa
(D**2 and an equivalent C4 of 2.3 pi**2/2 = 11.35).
"""
from __future__ import annotations

import pytest

from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_viv_response import (
    SpanVIVAmplitude,
)

EI = 3.786477222e7
M_E = 265.5401654


def _stress(bc: BoundaryConditionF105) -> float:
    inp = PipeSpanInput(
        od_m=0.3239, wt_m=0.0159, span_length_m=40.0, seabed_gap_m=0.5,
        current_velocity_ms=0.8, bc=bc,
    )
    amp = SpanVIVAmplitude(inp, 0.1, 0.5, 0.5, EI, M_E)
    return amp.stress_from_amplitude(0.5, 0.5, mode="CF")


def test_pinned_pinned_uses_d_times_d_minus_t():
    # 2 x 4.93 x 0.3239 x 0.3080 x 207e9 / 1600 x 0.5
    assert _stress(BoundaryConditionF105.PINNED_PINNED) == pytest.approx(
        63.62956388, rel=1e-3,
    )


def test_fixed_fixed_uses_c4_14_1():
    # 2 x 14.1 x 0.3239 x 0.3080 x 207e9 / 1600 x 0.5
    assert _stress(BoundaryConditionF105.FIXED_FIXED) == pytest.approx(
        181.983134, rel=1e-3,
    )


def test_fixed_to_pinned_ratio_is_table_c4_ratio():
    ratio = _stress(BoundaryConditionF105.FIXED_FIXED) / _stress(
        BoundaryConditionF105.PINNED_PINNED
    )
    assert ratio == pytest.approx(14.1 / 4.93, rel=1e-12)

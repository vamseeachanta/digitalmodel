"""#5794: the cross-flow amplitude peaks at V_R,1 (DNV-RP-F105 Feb 2006 Sec 4.4.4).

Case f105-cf-amplitude-rising (benchmarks/pipeline/cases.yaml): D 0.3239 m,
e/D >= 0.8, gamma_on,CF 1.2 (V_R,onset 2.5), K_sd 0.1, current dominated
(A_Z,1/D 0.9), V_R 4.0. V_R,1 = 5.434783; A_Z/D = 0.985 x 0.9 x 1.5/2.934783.
Before the fix the peak sat at V_R,onset + 2.5 = 5.0 and gave 0.5319.
"""
from __future__ import annotations

import pytest

from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_viv_response import (
    SpanVIVAmplitude,
    _cf_peak_Vr,
)

EI = 3.786477222e7
M_E = 265.5401654


def _amp(current_ms: float) -> SpanVIVAmplitude:
    inp = PipeSpanInput(
        od_m=0.3239, wt_m=0.0159, span_length_m=40.0,
        seabed_gap_m=0.5, current_velocity_ms=current_ms,
    )
    return SpanVIVAmplitude(inp, 0.1, 0.5, 0.5, EI, M_E)


def test_peak_reduced_velocity_v_r1():
    assert _cf_peak_Vr(2.5, 0.9) == pytest.approx(5.434783, rel=1e-6)


def test_rising_branch_matches_benchmark_case():
    # V_R = 0.6478 / (0.5 x 0.3239) = 4.0
    assert _amp(0.6478).cf_amplitude_over_D(alpha=1.0) == pytest.approx(
        0.4531, rel=1e-4,
    )


def test_peak_amplitude_reached_at_v_r1():
    current = 5.434783 * 0.5 * 0.3239
    assert _amp(current).cf_amplitude_over_D(alpha=1.0) == pytest.approx(
        0.985 * 0.9, rel=1e-5,
    )

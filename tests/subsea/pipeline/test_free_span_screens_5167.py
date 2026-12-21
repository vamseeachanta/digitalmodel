"""Allowable span length from DNV-RP-F105 (February 2006) Sec. 2.3.3 and 2.3.4 (#5167).

Case: 0.5 m x 0.025 m steel pipe, pinned-pinned, gap 0.5 m, Uc = 0.8 m/s.
"""

import json
import math
from dataclasses import replace

import pytest

from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
from digitalmodel.subsea.pipeline.span_rectification import router


def span(**changes):
    base = PipeSpanInput(0.5, 0.025, 30.0, current_velocity_ms=0.8, wave_velocity_ms=0.0,
                         seabed_gap_m=0.5, gamma_on_CF=1.2)
    return replace(base, **changes)


def frequency_constant(content_density):
    """f1 L^2 = 9.87 / (2 pi) sqrt(EI / m_e), from the definitions."""
    inner = 0.45
    ei = 207e9 * math.pi / 64 * (0.5**4 - inner**4)
    mass = math.pi / 4 * (7850 * (0.25 - inner**2) + content_density * inner**2 + 1025 * 0.25)
    return 9.87 / (2 * math.pi) * math.sqrt(ei / mass)


@pytest.mark.parametrize(
    "content, wave, in_line, cross_flow",
    [(100, 0.0, 22.56, 33.87), (100, 0.3, 18.91, 28.89), (900, 0.0, 21.20, 32.04), (900, 0.3, 17.79, 27.32)],
)
def test_screen_lengths(content, wave, in_line, cross_flow):
    limits = SpanAllowableLength(span(content_density_kgm3=content, wave_velocity_ms=wave), 1500).limits()
    assert limits.in_line_m == pytest.approx(in_line, abs=0.05)
    assert limits.cross_flow_m == pytest.approx(cross_flow, abs=0.05)
    assert limits.allowable_m == limits.in_line_m
    assert "2.3.3" in limits.criterion


def test_lengths_satisfy_the_clause_at_equality():
    inp = span(content_density_kgm3=100, wave_velocity_ms=0.3)
    limits = SpanAllowableLength(inp, 1500).limits()
    k = frequency_constant(100)
    length = limits.in_line_m
    alpha = 0.8 / 1.1
    assert k / length**2 / 1.4 == pytest.approx(
        0.8 / (1.0 / 1.1 * 0.5) * (1 - length / 0.5 / 250) / alpha
    )
    assert k / limits.cross_flow_m**2 / 1.4 == pytest.approx(1.1 / (3.0 / 1.2 * 0.5))


def test_cross_flow_governs_when_the_in_line_onset_is_relaxed():
    limits = SpanAllowableLength(span(gamma_on_IL=0.1), 1500).limits()
    assert limits.allowable_m == limits.cross_flow_m
    assert "2.3.4" in limits.criterion


def test_compression_shortens_and_tension_lengthens_the_span():
    base = SpanAllowableLength(span(), 1500).max_span_m()
    assert SpanAllowableLength(span(effective_axial_force_N=-500e3), 1500).max_span_m() < base
    assert SpanAllowableLength(span(effective_axial_force_N=500e3), 1500).max_span_m() > base


@pytest.mark.parametrize("wave, required", [(0.3, False), (0.4, True), (1.0, True)])
def test_wave_fatigue_flag_follows_sec_2_3_6(wave, required):
    # Uc / (Uc + Uw) > 2/3 holds below Uw = 0.4 m/s at Uc = 0.8 m/s.
    assert SpanAllowableLength(span(wave_velocity_ms=wave), 1500).wave_fatigue_check_required is required


def test_expected_scour_span_is_not_the_allowable_span():
    inner = 0.45
    weight = 9.81 * math.pi / 4 * (7850 * (0.25 - inner**2) + 900 * inner**2 - 1025 * 0.25)
    assert SpanAllowableLength(span(), weight).expected_scour_span_m() == pytest.approx(43.68, abs=0.01)


def rectification(tmp_path, **pipe):
    return {
        "_config_dir_path": str(tmp_path),
        "span_rectification": {
            "pipe_span": {"od_m": 0.5, "wt_m": 0.025, "span_length_m": 30.0, "content_density_kgm3": 100.0,
                          "bc": "pinned-pinned", "environment": "seawater_cp", **pipe},
            "actual_span_length_m": 20.0,
        },
    }


def test_rectification_uses_waves_and_names_what_it_does_not_check(tmp_path):
    cfg = rectification(tmp_path, current_velocity_ms=0.8, wave_velocity_ms=0.3)
    result = router(cfg)["span_rectification"]["result"]
    # 20 m passed the old 20.57 m limit; the clause gives 18.91 m.
    assert result["allowable_span_m"] == pytest.approx(18.91, abs=0.05)
    assert result["screening_status"] == "fail"
    assert result["uls_check"].startswith("NOT_EVALUATED")
    assert result["wave_fatigue_check_required"] is False
    written = json.loads(open(cfg["span_rectification"]["summary_json"], encoding="utf-8").read())
    assert "2.3.3" in written["result"]["allowable_span_criterion"]


def test_rectification_resolves_a_sea_state_and_refuses_still_water(tmp_path):
    sea = rectification(tmp_path, current_velocity_ms=0.8, Hs_m=4.0, Tp_s=10.0, water_depth_m=30.0)
    calm = rectification(tmp_path, current_velocity_ms=0.8)
    lengths = [router(cfg)["span_rectification"]["result"]["allowable_span_m"] for cfg in (sea, calm)]
    assert lengths[0] < lengths[1]
    with pytest.raises(ValueError, match="no flow velocity"):
        router(rectification(tmp_path, current_velocity_ms=0.0))

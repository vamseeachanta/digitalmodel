# ABOUTME: The demo_01 allowable span is the DNV-RP-F105 (2006) Sec. 2.3 limit of SpanAllowableLength, never more.
"""Allowable span of demo_01 against ``SpanAllowableLength`` and against the clauses.

Run with:
    PYTHONPATH=examples/demos/gtm:src \\
        .venv/bin/python -m pytest examples/demos/gtm/tests/test_demo_01_span_limit.py -q
"""
from __future__ import annotations

import json
import math
from functools import lru_cache
from pathlib import Path

import pytest

import demo_01_dnv_freespan_viv as demo
from digitalmodel.subsea.pipeline.free_span import PipeSpanInput, SpanAllowableLength

_GTM_DIR = Path(demo.__file__).resolve().parent
_PIPE_8IN = dict(od_m=0.2191, wt_m=0.00818)
_COMMITTED = json.loads(
    (_GTM_DIR / "results" / "demo_01_freespan_results.json").read_text(encoding="utf-8")
)


@lru_cache(maxsize=None)
def _module_limits(od, wt, exposed, current, gap, content=800.0):
    """The module on the coated pipe, with EI and mass from the definitions."""
    bore = od - 2 * wt
    stiffness = 207e9 * math.pi / 64 * (od**4 - bore**4)
    added = 1.0 if gap >= 0.8 else 0.68 + 1.6 / (1.0 + 5.0 * gap)  # Sec. 6.9.1
    mass = math.pi / 4 * (7850 * (od**2 - bore**2) + 950 * (exposed**2 - od**2)
                          + content * bore**2 + added * 1025 * exposed**2)
    inp = PipeSpanInput(exposed, wt, 10.0, content_density_kgm3=content,
                        current_velocity_ms=current, seabed_gap_m=min(gap, 1.0) * exposed)
    return SpanAllowableLength(inp, 0.0, m_e=mass, EI=stiffness).limits()


def test_no_committed_case_exceeds_the_module_limit():
    """All 680 committed cases: limits and verdicts against the module."""
    assert len(_COMMITTED["cases"]) == 680
    for case in _COMMITTED["cases"]:
        limits = _module_limits(case["od_m"], case["wt_m"], case["od_exposed_m"],
                                case["v_current_ms"], float(case["e_over_d"]))
        reported = case["max_allowable_span_m"]
        assert reported <= limits.allowable_m, case["case_id"]
        assert reported == pytest.approx(limits.allowable_m, abs=0.02), case["case_id"]
        assert case["in_line_limit_m"] <= limits.in_line_m
        assert case["cross_flow_limit_m"] <= limits.cross_flow_m
        if case["status"] == "PASS":
            assert case["span_m"] <= limits.allowable_m, case["case_id"]
        else:
            assert case["span_m"] > limits.allowable_m, case["case_id"]


@pytest.mark.parametrize("current", [0.2, 0.6, 1.0, 2.5])
@pytest.mark.parametrize("gap", [0.0, 0.5, 1.0, float("inf")])
def test_bare_pipe_never_exceeds_the_module_defaults(current, gap):
    """Without coating the module needs no override: steel, contents and gap only."""
    od = _PIPE_8IN["od_m"]
    inp = PipeSpanInput(**_PIPE_8IN, span_length_m=10.0, content_density_kgm3=800.0,
                        current_velocity_ms=current, seabed_gap_m=min(gap, 1.0) * od)
    module = SpanAllowableLength(inp, 0.0).max_span_m()
    span = demo.calc_max_allowable_span(**_PIPE_8IN, v_current=current, e_over_d=gap,
                                        coating_thickness_m=0.0)
    assert span <= module
    assert span == pytest.approx(module, rel=1e-4)


def test_8_inch_pipe_at_1_m_s_satisfies_both_clauses_at_equality():
    """Reported 15.9 m before; Sec. 2.3.3 gives 7.95 m bare and 7.97 m with 3 mm coating."""
    bare = demo.calc_max_allowable_span_status(**_PIPE_8IN, v_current=1.0, coating_thickness_m=0.0)
    assert bare["span_m"] == pytest.approx(7.948, abs=0.001)
    coated = demo.calc_max_allowable_span_status(**_PIPE_8IN, v_current=1.0)
    diameter = 0.2191 + 0.006

    def frequency(span):
        return demo.calc_natural_frequency(**_PIPE_8IN, span_m=span)

    # Sec. 2.3.3: gamma_IL 1.4 (Table 2-1), onset 1.0 / 1.1 (Sec. 4.3.5, Table 2-2).
    length = coated["in_line_m"]
    assert frequency(length) / 1.4 == pytest.approx(
        1.0 * 1.1 / diameter * (1 - length / diameter / 250))
    # Sec. 2.3.4: gamma_CF 1.4 (Table 2-1), onset 3.0 / 1.2 (Sec. 4.4.4, Table 2-2).
    assert frequency(coated["cross_flow_m"]) / 1.4 == pytest.approx(1.0 * 1.2 / (3.0 * diameter))
    assert coated["span_m"] == length
    assert "2.3.3" in coated["criterion"]


def test_in_line_violation_is_a_failure():
    """A span between the two limits was INLINE_ONLY and counted as acceptable."""
    limit = demo.calc_max_allowable_span_status(**_PIPE_8IN, v_current=1.0)
    between = (limit["in_line_m"] + limit["cross_flow_m"]) / 2
    assert demo.screen_span(limit["in_line_m"], limit) == "PASS"
    assert demo.screen_span(between, limit) == "FAIL_IL"
    assert demo.screen_span(limit["cross_flow_m"] * 1.001, limit) == "FAIL_CF"
    for row in _COMMITTED["summary"]:
        assert row["Pass %"] == f"{row['PASS'] / row['Cases'] * 100:.0f}%"
        assert row["PASS"] + row["FAIL_IL"] + row["FAIL_CF"] == row["Cases"]


def test_a_small_gap_never_lengthens_the_span():
    """Sec. 4.4.6 lowers the cross-flow onset near the seabed; the demo used to raise it."""
    near = demo.calc_max_allowable_span_status(**_PIPE_8IN, v_current=0.6, e_over_d=0.1)
    far = demo.calc_max_allowable_span_status(**_PIPE_8IN, v_current=0.6, e_over_d=5.0)
    assert near["in_line_m"] < far["in_line_m"]
    assert near["cross_flow_m"] < far["cross_flow_m"]


def test_reported_limit_is_rounded_down():
    assert demo.round_down_span(7.9979) == 7.99
    assert demo.round_down_span(None) is None
    assert demo.round_down_span(math.inf) is None


def test_no_current_has_no_limit():
    status = demo.calc_max_allowable_span_status(**_PIPE_8IN, v_current=0.0)
    assert status["span_m"] is None
    assert status["status"] == demo.MAX_SPAN_STATUS_NO_CURRENT


def test_report_names_the_edition_and_what_it_does_not_check():
    html = (_GTM_DIR / "output" / "demo_01_freespan_report.html").read_text(encoding="utf-8")
    assert "DNV-RP-F105 (February 2006)" in html
    assert "Sec. 2.3.1 requires the ULS criterion" in html
    assert "INLINE_ONLY" not in html
    assert "acceptable for most" not in html

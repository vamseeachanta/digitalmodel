"""Animation of the averaging periods and the formulas behind the ratio tables (#5003).

The animation's last frame must be Figure 1 and Table 1; each formula's worked
number must be its table's number; both builders must give the same text twice.
"""
from __future__ import annotations

import json
import math
import re
from pathlib import Path

import pytest

from digitalmodel.wind import mathml, mooring, mooring_animation as anim, mooring_formulas as formulas

DOCS = Path(__file__).resolve().parents[2]/"docs/domains/wind"


@pytest.fixture(scope="module")
def data():
    return anim.animation_data()


def test_animation_output_is_deterministic(data):
    assert anim.widget(data=data) == anim.widget(data=anim.animation_data())
    assert formulas.parts() == formulas.parts()
    assert formulas.mathml() == formulas.mathml()


def test_animation_makes_no_external_request(data):
    html = anim.widget(data=data) + anim.ANIMATION_JS + anim.ANIMATION_CSS
    # The only URL is the SVG namespace; links stay inside the page.
    assert set(re.findall(r"https?://[^\s\"'<>)]+", html)) == {"http://www.w3.org/2000/svg"}
    assert not re.search(r"<script[^>]+src=|<link |@import|<img ", html)
    assert re.findall(r"url\(([^)]*)\)", html) == ["#wa-clip"]


def test_animation_colours_match_the_static_figures(data):
    want = {"1 h": "#0072B2", "10 min": "#009E73", "1 min": "#CC79A7", "30 s": "#D55E00", "3 s": "#E69F00"}
    assert {p["key"]: p["colour"] for p in data["periods"]} == want
    svg = anim.svg(data)
    for colour in want.values():
        assert colour in svg


def test_last_frame_is_figure_1_and_table_1(data):
    """The largest means recomputed from the embedded slice give Table 1's windows and values."""
    speed, rows = mooring.averaging_trace()
    peaks = anim.final_peaks(data)
    for r in rows:
        value, start, end = peaks[r["period"]]
        assert value == pytest.approx(r["record_m_s"], abs=5e-4)
        assert (start, end) == (r["start_s"], r["end_s"])
    # The slice is the Figure 1 zoom with one minute before it, sample for sample.
    assert (data["t0"], data["t1"]) == (900.0, 1400.0) and data["dt"] == 0.5
    assert data["speed"] == [round(float(v), anim.DIGITS) for v in speed[int(840/0.5):int(1400/0.5)]]
    assert data["u0"] == pytest.approx(rows[0]["formula_m_s"], abs=1e-6)


def test_animation_runs_over_the_key_period_only(data):
    """Every short largest mean of the hour ends inside the zoom; the hour and 10 min are fixed references."""
    by = {p["key"]: p for p in data["periods"]}
    for key in anim.EVENTS:
        assert data["t0"] < by[key]["end"] <= data["t1"], key
    for key in ("1 h", "10 min"):
        assert key not in anim.EVENTS
    svg = anim.svg(data)
    assert svg.count('class="wa-peak"') == len(anim.EVENTS) and svg.count('class="wa-ratio"') == len(anim.EVENTS)
    # Labels are placed once in the drawing; the script moves no label and redraws no trace.
    js = anim.ANIMATION_JS
    assert "setAttribute('y'" not in js and "points" not in js and "innerHTML" not in js


def test_page_prose_matches_the_last_frame(data):
    """Animation text: a 3 s gust 37 % above the hourly mean gives 88 % more force."""
    g = anim.final_peaks(data)["3 s"][0]/data["u0"]
    page = (DOCS/"mooring-wind-basis.md").read_text(encoding="utf-8")
    assert f"{round((g-1)*100)} % above" in page and f"{round((g*g-1)*100)} % more force" in page


def test_controls_and_reduced_motion():
    w = anim.widget()
    assert 'id="wa-play"' in w and 'type="range" id="wa-scrub"' in w
    js = anim.ANIMATION_JS
    assert "prefers-reduced-motion: reduce" in js
    # The last frame is drawn before anything plays; autoplay only without the reduced-motion request.
    assert js.index("draw(t1);\nvar calm") < js.index("if(!calm")
    assert "beforeprint" in js


def test_mathml_nodes():
    node = mathml.frac(mathml.sub("F", "t"), mathml.sub("F", mathml.text("1 h")))
    assert node.tex == r"\frac{F_{t}}{F_{\text{1 h}}}"
    assert node.mml == "<mfrac><msub><mi>F</mi><mi>t</mi></msub><msub><mi>F</mi><mtext>1 h</mtext></msub></mfrac>"
    assert mathml.text(" s").mml == "<mtext>\u00a0s</mtext>"
    assert mathml.math_fence([mathml.mi("x")]) == "```math\nx\n```"
    assert "<math display=\"block\">" in mathml.math_block([mathml.mi("x")], "x")


def test_formula_worked_numbers_are_the_table_numbers():
    table8 = next(r for r in mooring.gust_ratios() if r["speed_kn"] == 60)
    ex = formulas.ratio_example()
    assert ex["iu"] == pytest.approx(0.06*(1 + 0.043*60*mooring.KNOT))
    assert ex["g3"] == pytest.approx(1 - 0.41*ex["iu"]*math.log(3/3600))
    assert f'{ex["f3"]:.2f}' == f'{table8["r3"]**2:.2f}' == "1.98"
    assert f'{formulas.mixup_example()["ratio"]:.2f}' == "1.62"
    study = mooring.spectrum_study()
    assert formulas.peak_example()["mean_ratio"] == pytest.approx(study[0]["mean_force_N"]/mooring.comparison()[0]["F0_N"])
    assert f'{formulas.spread_example()["api"]*100:+.1f}' == "-5.6"


def test_every_math_fence_has_its_mathml_on_the_page():
    page = (DOCS/"mooring-wind-basis.md").read_text(encoding="utf-8")
    html = (DOCS/"mooring-wind-basis.html").read_text(encoding="utf-8")
    fences = re.findall(r"```math\n(.*?)\n```", page, re.S)
    table = formulas.mathml()
    assert len(fences) == 5 and set(fences) == set(table)
    for block in table.values():
        assert block in html
    assert "```math" not in html and "<!-- /generated" not in html
    # Every ratio table has its formula block just above it.
    for key in ("mixup", "ratios", "peaks", "spread"):
        assert re.search(rf"<!-- /generated:formula-[a-z]+ -->\n\n(?:[^\n]*\n\n)?<!-- generated:{key} -->", page), key


def test_animation_is_on_the_page_once_and_only_where_used():
    html = (DOCS/"mooring-wind-basis.html").read_text(encoding="utf-8")
    # Once in the script (no autoplay) and once in the style (no fade).
    assert html.count('id="wind-anim"') == 1 and html.count("prefers-reduced-motion") == 2
    payload = re.search(r'<script type="application/json" id="wind-anim-data">(.*?)</script>', html)[1]
    assert json.loads(payload) == anim.animation_data()
    pressure = (DOCS/"loads-as-pressure.html").read_text(encoding="utf-8")
    assert "wind-anim" not in pressure and 'class="eq"' not in pressure

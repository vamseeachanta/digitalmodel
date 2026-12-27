"""Offline SVG weight pie and section-length bars in the jumper report (#9058, slice 2 of #479).

The figures are plain inline SVG, so they show without JavaScript (also in the
WeasyPrint PDF). Each slice or bar carries its value in ``data-value``.
"""
import math

from bs4 import BeautifulSoup
import numpy as np
import pytest

from digitalmodel.marine_ops.installation import jumper_report
from digitalmodel.marine_ops.installation.jumper_installation import PipelineOutput
from digitalmodel.marine_ops.installation.jumper_lift import run_jumper_analysis

SECTION = {"name": "A", "line_type": "pipe", "length_m": 1.0}


@pytest.fixture(scope="module")
def soup(tmp_path_factory):
    output = PipelineOutput(config_name="svg", timestamp="2026-12-27T00:00:00",
                            jumper_analysis=run_jumper_analysis())
    html = jumper_report.write_installation_report(output, str(tmp_path_factory.mktemp("svg")))
    return BeautifulSoup(html.read_text(encoding="utf-8"), "html.parser"), output.jumper_analysis


def _values(figure, tag):
    return [float(node["data-value"]) for node in figure.select("svg [data-value]") if node.name == tag]


def test_two_svg_figures_with_captions(soup):
    page, _ = soup
    pie, bars = page.select_one("figure#jumper-weight-svg"), page.select_one("figure#jumper-lengths-svg")
    assert pie is not None and bars is not None
    assert "weight" in pie.figcaption.get_text().lower()
    assert "length" in bars.figcaption.get_text().lower()


def test_pie_slices_sum_to_grand_total(soup):
    page, analysis = soup
    weight = analysis["weight_check"]
    slices = _values(page.select_one("figure#jumper-weight-svg"), "path")
    assert len(slices) == 7
    assert slices[:4] == [8682.0, 8309.0, 6134.0, 8730.0]
    assert math.fsum(slices) == pytest.approx(weight["grand_total_kg"], abs=1e-6)
    assert math.fsum(slices) == pytest.approx(47200.032, abs=1e-3)


def test_bars_sum_to_total_section_length(soup):
    page, _ = soup
    bars = _values(page.select_one("figure#jumper-lengths-svg"), "rect")
    assert len(bars) == 27
    assert math.fsum(bars) == pytest.approx(74.242, abs=1e-3)


def test_no_external_link_or_resource(soup):
    page, _ = soup
    for figure in page.select("figure"):
        assert "http" not in str(figure)
    for node in page.find_all(True):
        for attr in ("href", "src", "xlink:href"):
            assert not str(node.get(attr, "")).startswith("http")


def test_single_slice_draws_full_circle_and_zero_slice_is_kept():
    svg = BeautifulSoup(jumper_report.weight_pie_svg({"Only": np.int32(5), "Empty": 0.0}), "html.parser")
    assert svg.select_one("circle[data-value]")["data-value"] == "5.0"
    assert [float(n["data-value"]) for n in svg.select("[data-value]")] == [5.0, 0.0]


def test_labels_are_escaped():
    figure = jumper_report.section_bar_svg([{**SECTION, "name": "<script>x</script>"}])
    assert "<script>" not in figure and "&lt;script&gt;" in figure


@pytest.mark.parametrize("value", [math.nan, math.inf, -1.0, True, np.bool_(True), None, 1j, "1",
                                   np.timedelta64(1, "s"), np.datetime64("2026-01-01")])
def test_pie_refuses_bad_weight(value):
    with pytest.raises((TypeError, ValueError)):
        jumper_report.weight_pie_svg({"KIT1": 1.0, "bad": value})


@pytest.mark.parametrize("value", [math.nan, -0.5, False, None, 2j, "1.0", np.timedelta64(1, "s")])
def test_bars_refuse_bad_length(value):
    with pytest.raises((TypeError, ValueError)):
        jumper_report.section_bar_svg([SECTION, {**SECTION, "length_m": value}])


@pytest.mark.parametrize("call", [
    lambda: jumper_report.weight_pie_svg({}),
    lambda: jumper_report.weight_pie_svg({"a": 0.0, "b": 0.0}),
    lambda: jumper_report.weight_pie_svg({1: 1.0}),
    lambda: jumper_report.section_bar_svg([]),
    lambda: jumper_report.section_bar_svg([{"name": "A", "line_type": "pipe"}]),
    lambda: jumper_report.section_bar_svg([{**SECTION, "name": None}]),
    lambda: jumper_report.section_bar_svg([{**SECTION, "length_m": 0.0}]),
])
def test_empty_zero_total_and_malformed_inputs_refused(call):
    with pytest.raises((TypeError, ValueError, KeyError)):
        call()


def test_tallest_bar_reaches_plot_top_and_int32_lengths_accepted():
    figure = jumper_report.section_bar_svg([{**SECTION, "length_m": np.int32(3)},
                                            {**SECTION, "name": "B", "length_m": 0.1 * 3}])
    rects = BeautifulSoup(figure, "html.parser").select("rect[data-value]")
    assert [float(r["data-value"]) for r in rects] == [3.0, 0.1 * 3]
    tall, short = (float(r["height"]) for r in rects)
    assert math.isclose(short / tall, 0.1, rel_tol=1e-9)

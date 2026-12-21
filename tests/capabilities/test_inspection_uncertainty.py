"""Read back the offline charts and check the synthetic arithmetic by hand."""

import json
import re
from math import sqrt
from xml.etree import ElementTree

import pytest

from scripts.capabilities import build_inspection_uncertainty as chart


def test_page_and_decision_sequence():
    page = chart.PAGE.read_text(encoding="utf-8")
    assert page == chart.render()
    headings = [
        "Measure ↓",
        "Model ↓",
        "Quantify uncertainty ↓",
        "Decide ↓",
        "Reinspect ↩ Measure",
        "Observed",
        "Illustrative matrix",
        "installation-heading-explorer.html",
    ]
    positions = [page.index(label) for label in headings]
    assert positions == sorted(positions)
    assert page.count("<summary>") == 6
    for label in ("Input —", "Output —", "Missing —", "Criterion —"):
        assert page.count(label) == 5
    assert "2027.36 in decimal years" in page
    assert "95% bands for latent thickness" in page
    assert "Remaining life gives no probability of failure" in page
    assert "L2<br>Before" in page and "M2<br>After" in page
    assert chart.PAGE.with_name("installation-heading-explorer.html").is_file()
    assert "https:" not in page and "http:" not in page


def test_saved_observations_and_threshold():
    page = chart.PAGE.read_text(encoding="utf-8")
    data = json.loads(page.split("<pre>")[1].split("</pre>")[0])
    assert data["synthetic"] is True
    assert data["threshold_mm"] == 10
    assert list(data["readings_mm"].items()) == [
        ("2020", 12),
        ("2021", 11.82),
        ("2022", 11.59),
        ("2023", 11.4),
        ("2024", 11.2),
    ]
    svg = ElementTree.fromstring(re.search(r"<svg.*?</svg>", page, re.S).group())
    # Each year advances 22 px and a 1 mm loss moves down 48 px from y=26.
    assert [
        tuple(
            map(
                float,
                p.get("transform")
                .removeprefix("translate(")
                .removesuffix(")")
                .split(","),
            )
        )
        for p in svg.findall("circle")
    ] == [(36, 26), (58, 34.64), (80, 45.68), (102, 54.8), (124, 64.4)]
    assert svg.find("path[@d='M36 122H344']") is not None
    assert "Limit 10.000 mm" in page and "end of life occurs at 10.000 mm" in page


@pytest.mark.parametrize(
    "key,style,rate,variance,label",
    [
        # Sum t² = 30. Sum t*loss = .18 + .82 + 1.8 + 3.2 = 6.
        (
            "straight_line",
            "line",
            1 / 5,
            1 / 3000,
            "2030.00</strong> (2028.48–2032.18)",
        ),
        # Prior adds 25 to 30 and 25 * .3 to 6. Rate = 13.5/55.
        ("linear_gp", "gp", 27 / 110, 1 / 5500, "2028.15</strong> (2027.36–2029.13)"),
    ],
)
def test_plotted_bands_and_range_labels(key, style, rate, variance, label):
    page = chart.PAGE.read_text(encoding="utf-8")
    model = json.loads(page.split("<pre>")[1].split("</pre>")[0])[key]
    assert model["rate_mm_per_year"] == pytest.approx(rate)
    assert label in page
    polygon = re.search(rf'<g class="{style}"><polygon points="([^"]+)"', page)[1]
    # For each line r*(year - 2020) must equal the 2 mm loss at crossing.
    for idx, sign in enumerate([1, 0, -1]):
        slope = rate + sign * 1.96 * sqrt(variance)
        assert slope * (model["crossing_years"][idx] - 2020) == pytest.approx(2)
        for year, values in model["forecast_mm"].items():
            loss = (int(year) - 2020) * slope
            assert 12 - values[idx] == pytest.approx(loss)
            if sign:
                x = {"2024": 124, "2034": 344}[year]
                assert f"{x},{26 + 48 * loss:.3f}" in polygon

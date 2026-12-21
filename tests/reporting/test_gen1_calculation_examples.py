"""Worked calculations and their published HTML counterparts in examples/reporting."""

import json
import math
import re
from html import unescape
from pathlib import Path

import numpy as np
import pytest
import yaml

EXAMPLES = Path(__file__).resolve().parents[2] / "examples" / "reporting"

# One numerical checkpoint per report. The scour example only evaluates flow ratios.
CHECKPOINTS = [
    ("fatigue-pipeline-girth-weld", "D_{factored}", 14.76),
    ("fatigue-scr-touchdown", "T_{calc}", 781.3),
    ("fatigue-sn-curve-dnv-rp-c203", "delta_sigma_allow", 48.53),
    ("geotechnical-anchor-capacity", "Q", 9283.93),
    ("geotechnical-scour-assessment", "theta_cw", 0.727),
    ("on-bottom-stability-dnv-rp-f109", "W_{s,req}", 1116.15),
    ("on-bottom-stability-pipeline", r"\eta_{lat}", 0.7137),
    ("pipeline-stability-dnv-rp-f109", "U_lat", 0.52),
    ("portfolio-beta-energy-benchmark", r"\beta", 1.0),
    ("resource-estimation-monte-carlo", "EUR_{det}", 4499640),
    ("sepd-decline-unconventional", "Q(1825)", 477519),
    ("type-curve-matching-fetkovich", "b", 0.5),
]


def read_report(name):
    return yaml.safe_load((EXAMPLES / f"{name}.yaml").read_text(encoding="utf-8"))


def values(rows):
    return {row["symbol"]: row["value"] for row in rows}


@pytest.mark.parametrize("name,symbol,expected", CHECKPOINTS)
def test_worked_report(name, symbol, expected):
    report = read_report(name)
    html = unescape((EXAMPLES / f"{name}.html").read_text(encoding="utf-8"))
    headings = re.findall(r"<h2>(.*?)</h2>", html)
    assert headings[:6] == [
        "Scope",
        "Design Basis",
        "Inputs",
        "Methodology",
        "Calculations",
        "Outputs",
    ]

    scope = report["scope"]
    assert scope["objective"].strip() and scope["objective"] in html
    for items in (
        scope["inclusions"],
        scope["exclusions"],
        scope["limitations"],
        report["design_basis"]["codes"],
    ):
        assert items and all(item.strip() and item in html for item in items)

    # The plots supply inputs such as the stress counts and sea-state shares.
    charts = dict(
        re.findall(
            r'new Chart\(document.getElementById\("chart-(.*?)"\), (.+)\);', html
        )
    )
    for chart in report.get("charts", []):
        plotted = json.loads(charts[chart["id"]])["data"]
        for series, dataset in zip(chart["datasets"], plotted["datasets"], strict=True):
            if chart["type"] == "bar":
                pairs = zip(plotted["labels"], dataset["data"], strict=True)
                assert series["data"] == [list(pair) for pair in pairs]
            else:
                assert series["data"] == [[pt["x"], pt["y"]] for pt in dataset["data"]]

    steps = report["calculations"]
    assert len(steps) >= 3
    assert len(steps) == html.count('class="calc-step"')
    for number, step in enumerate(steps, 1):
        assert step["step"] == number
        assert step["description"].strip()
        assert f"Step {number}: {step['description']}" in html
        assert step["detail"].strip() and step["detail"].strip() in html
        if "code_clause" in step:
            assert step["code_clause"] in html

    worked = "\n".join(step["detail"] for step in steps)
    assert values(report["outputs"])[symbol] == expected
    assert re.search(rf"(?<![\d.]){re.escape(str(expected))}(?!\d)", worked)
    output_table = html.split("<h2>Outputs</h2>")[1].split("</table>")[0]
    assert re.search(
        rf"\${re.escape(symbol)}\$\s*</td>\s*<td>{re.escape(str(expected))}</td>",
        output_table,
    )

    for output in report["outputs"]:
        if "pass_fail" not in output:
            continue
        minimum = output["symbol"] in {"T_{calc}", "R^2"}
        value, limit = output["value"], output["limit"]
        passes = value >= limit if minimum else value <= limit
        verdict = "PASS" if passes else "FAIL"
        assert output["pass_fail"].upper() == verdict
        row = output_table.split(f"${output['symbol']}$")[1].split("</tr>")[0]
        assert f">{verdict}</span>" in row
        assert f"{'≥' if minimum else '≤'} {limit}</td>" in row


def test_scour_depth_remains_withdrawn():
    report = read_report("geotechnical-scour-assessment")
    assert "SUPERSEDED" in report["methodology"]["description"]
    assert "NOT_EVALUATED" in report["calculations"][-1]["detail"]
    for output in report["outputs"]:
        if output["symbol"] in {"S", "S/D"}:
            assert "withdrawn" in output["name"]


def test_allowable_stress_uses_the_high_cycle_branch():
    report = read_report("fatigue-sn-curve-dnv-rp-c203")
    inputs = values(report["inputs"])
    required = inputs["n"] * inputs["DFF"]
    assert required == 15_000_000
    allowable = (10 ** inputs["loga_2"] / required) ** (1 / inputs["m_2"])
    assert values(report["outputs"])["delta_sigma_allow"] == pytest.approx(
        allowable, abs=0.005
    )


def test_resource_estimates_reproduce_from_point_inputs_and_seeded_draws():
    report = read_report("resource-estimation-monte-carlo")
    inputs = values(report["inputs"])
    oil = (
        7758
        * inputs["A"]
        * inputs["h"]
        * inputs[r"\phi"]
        * (1 - inputs["S_w"])
        / inputs["B_{oi}"]
    )
    outputs = values(report["outputs"])
    assert outputs["EUR_{det}"] == oil * inputs["RF"]
    assert report["data_tables"][0]["rows"][-1] == [
        "Deterministic",
        outputs["EUR_{det}"],
    ]

    rng = np.random.default_rng(42)
    n = 10_000
    area = rng.triangular(500, 640, 800, n)
    pay = rng.normal(50, 10, n)
    porosity = rng.uniform(0.15, 0.25, n)
    water = rng.uniform(0.20, 0.35, n)
    formation = rng.triangular(1.1, 1.2, 1.4, n)
    recovery = rng.triangular(0.10, 0.15, 0.25, n)
    eur = 7758 * area * pay * porosity * (1 - water) / formation * recovery
    assert [outputs[key] for key in ("P90", "P50", "P10")] == pytest.approx(
        np.percentile(eur, [10, 50, 90]), abs=0.5
    )
    assert outputs[r"\mu"] == pytest.approx(eur.mean(), abs=0.5)
    counts, edges = np.histogram(eur, bins=np.arange(15) * 1_000_000)
    assert report["charts"][0]["datasets"][0]["data"] == [
        [left + 500_000, count] for left, count in zip(edges[:-1], counts)
    ]


def test_sepd_rates_and_volumes_follow_the_worked_integral():
    report = read_report("sepd-decline-unconventional")
    inputs = values(report["inputs"])
    assert inputs["n"] == 0.5

    def forecast(days):
        x = math.sqrt(days / inputs[r"\tau"])
        rate = inputs["q_i"] * math.exp(-x)
        volume = 2 * inputs[r"\tau"] * (inputs["q_i"] - (1 + x) * rate)
        return rate, volume

    for days, rate, volume in report["data_tables"][0]["rows"]:
        q, cumulative = forecast(days)
        assert rate == round(q, 2)
        assert volume == round(cumulative)
    for index, chart in enumerate(report["charts"]):
        for days, value in chart["datasets"][0]["data"]:
            assert value == round(forecast(days)[index])
    assert values(report["outputs"])["EUR"] == round(forecast(36500)[1])


def test_fetkovich_monthly_points_follow_the_matched_decline():
    report = read_report("type-curve-matching-fetkovich")
    inputs = values(report["inputs"])
    outputs = values(report["outputs"])
    series = report["charts"][0]["datasets"]
    times, rates = np.array(series[-1]["data"]).T
    assert len(times) == inputs["N"] == inputs["T"] == 24
    expected_times = np.arange(1, 25) / 12 * outputs["D_i"]
    assert times == pytest.approx(expected_times, abs=5e-7)
    b = outputs["b"]
    assert rates == pytest.approx((1 + b * expected_times) ** (-1 / b), abs=5e-7)
    for time, rate in series[1]["data"]:
        assert rate == pytest.approx((1 + b * time) ** (-1 / b), abs=5e-4)

"""On-bottom report example reproduces from its own inputs (#4277 item 48).

Covers the forces and both utilizations, from the example's equations eq1 to
eq5. Eq4 is clause 3.6.2 Eq. (3.38) and the factor is Table 3-5 (#5205).
"""

import math
import re
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability.simplified import (
    check_lateral_stability,
    check_vertical_stability,
)

EXAMPLE = Path(__file__).resolve().parents[3] / "examples" / "reporting"
YAML_PATH = EXAMPLE / "on-bottom-stability-pipeline.yaml"
HTML_PATH = EXAMPLE / "on-bottom-stability-pipeline.html"


@pytest.fixture(scope="module")
def report():
    data = yaml.safe_load(YAML_PATH.read_text(encoding="utf-8"))
    inputs = {item["symbol"]: item["value"] for item in data["inputs"]}
    outputs = {item["symbol"]: item["value"] for item in data["outputs"]}
    return inputs, outputs


def _recomputed(inputs):
    rho, d, u, a = inputs["\\rho_{sw}"], inputs["D"], inputs["U"], inputs["a"]
    f_d = 0.5 * rho * inputs["C_D"] * d * u**2
    f_l = 0.5 * rho * inputs["C_L"] * d * u**2
    f_i = rho * inputs["C_M"] * math.pi / 4 * d**2 * a
    vertical = check_vertical_stability(
        inputs["W_s"], f_l / 1000.0, inputs["\\gamma"]
    ).utilization
    lateral = check_lateral_stability(
        inputs["W_s"], (f_d + f_i) / 1000.0, f_l / 1000.0, inputs["\\mu"], inputs["\\gamma"]
    ).utilization
    return {
        "F_D": f_d, "F_L": f_l, "F_I": f_i,
        "\\eta_{vert}": vertical, "\\eta_{lat}": lateral,
    }


def test_yaml_outputs_reproduce_from_inputs(report):
    inputs, outputs = report
    for symbol, value in _recomputed(inputs).items():
        assert outputs[symbol] == pytest.approx(value, abs=5e-3 if symbol.startswith("F") else 5e-5), symbol
    # Independent: 1.32 * 230.625 / 2000 = 0.15221;
    # 1.32 * (179.375 + 331.07 + 0.6 * 230.625) / (0.6 * 2000) = 0.7137.
    assert outputs["\\eta_{vert}"] == pytest.approx(0.15221, abs=5e-6)
    assert outputs["\\eta_{lat}"] == pytest.approx(0.7137, abs=5e-5)


def test_rendered_html_matches_yaml(report):
    _, outputs = report
    html = HTML_PATH.read_text(encoding="utf-8")
    for label, symbol in (("Inertia force", "F_I"), ("Vertical utilization", "\\eta_{vert}"),
                          ("Lateral utilization", "\\eta_{lat}")):
        match = re.search(
            rf"<strong>{label}</strong></td>\s*<td[^>]*>[^<]*</td>\s*<td>([^<]+)</td>", html
        )
        assert match, label
        assert float(match.group(1)) == pytest.approx(outputs[symbol], rel=1e-12), label

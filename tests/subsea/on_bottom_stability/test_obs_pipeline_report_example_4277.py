"""On-bottom report example reproduces from its own inputs (#4277 item 48).

Covers the force outputs and the vertical utilization, which follow from the
example's stated equations eq1 to eq3 and eq5. The lateral utilization is not
asserted: the horizontal-load combination and the equation form (eq4 versus
the clause 3.6.2 helper) are pending an engineering ruling.
"""

import math
import re
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability.simplified import check_vertical_stability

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
    return {"F_D": f_d, "F_L": f_l, "F_I": f_i, "\\eta_{vert}": vertical}


def test_yaml_outputs_reproduce_from_inputs(report):
    inputs, outputs = report
    for symbol, value in _recomputed(inputs).items():
        assert outputs[symbol] == pytest.approx(value, abs=5e-3 if symbol.startswith("F") else 5e-5), symbol
    # Independent: 1.1 * 230.625 / 2000 = 0.12684.
    assert outputs["\\eta_{vert}"] == pytest.approx(0.12684, abs=5e-6)


def test_rendered_html_matches_yaml(report):
    _, outputs = report
    html = HTML_PATH.read_text(encoding="utf-8")
    for label, symbol in (("Inertia force", "F_I"), ("Vertical utilization", "\\eta_{vert}")):
        match = re.search(
            rf"<strong>{label}</strong></td>\s*<td[^>]*>[^<]*</td>\s*<td>([^<]+)</td>", html
        )
        assert match, label
        assert float(match.group(1)) == pytest.approx(outputs[symbol], rel=1e-12), label

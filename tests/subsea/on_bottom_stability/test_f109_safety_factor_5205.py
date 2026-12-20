"""No exported F109 safety factor is below Tables 3-5 to 3-8 (#5205)."""

from pathlib import Path

import pytest
import yaml

import digitalmodel.subsea.on_bottom_stability as obs
from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as f109

ROOT = Path(__file__).resolve().parents[3]
# DNV-RP-F109 (October 2010) Tables 3-5 to 3-8, normal safety class: sand, clay.
NORMAL = {"3-5": (1.32, 1.40), "3-6": (1.41, 1.50), "3-7": (1.50, 1.56), "3-8": (1.64, 1.64)}
NORMAL_MINIMUM = min(min(row) for row in NORMAL.values())


@pytest.mark.parametrize("module", [obs, f109])
def test_no_exported_factor_below_the_table_minimum(module):
    factors = {
        name: value for name, value in vars(module).items()
        if "gamma_sc" in name.lower() and isinstance(value, (int, float))
    }
    assert not {name: value for name, value in factors.items() if value < NORMAL_MINIMUM}
    assert not hasattr(module, "GAMMA_SC_NORMAL")


def test_required_weight_with_the_table_factor():
    # Eq. (3.38), F_H = 1000 N/m, F_L = 1000 N/m, mu = 0.6:
    # 1.32 x (1000 + 0.6 x 1000) / 0.6 = 3520 N/m; 1.1 would give 2933.3 N/m.
    margin = f109.absolute_stability_margin(3000.0, 1000.0, 1000.0, 0.6, gamma_SC=1.32)
    assert margin.required_weight_N_m == pytest.approx(3520.0)
    assert margin.is_stable is False


def test_example_inputs_state_a_table_factor():
    workflow = yaml.safe_load(
        (ROOT / "examples/workflows/on-bottom-stability-f109/input.yml").read_text(encoding="utf-8")
    )
    assert workflow["on_bottom_stability"]["safety_factor"] == NORMAL["3-6"][0]
    for name in ("on-bottom-stability-pipeline", "on-bottom-stability-dnv-rp-f109"):
        report = yaml.safe_load((ROOT / f"examples/reporting/{name}.yaml").read_text(encoding="utf-8"))
        inputs = {item["symbol"]: item["value"] for item in report["inputs"]}
        assert inputs["\\gamma"] == NORMAL["3-5"][0]


def test_f109_report_outputs_reproduce():
    report = yaml.safe_load(
        (ROOT / "examples/reporting/on-bottom-stability-dnv-rp-f109.yaml").read_text(encoding="utf-8")
    )
    out = {item["symbol"]: item["value"] for item in report["outputs"]}
    # 1.32 x (152.07 + 237.96 + 0.6 x 195.52) / (0.6 x 1837.81) = 0.6073
    # 1.32 x ((152.07 + 237.96) / 0.6 + 195.52) = 1116.15 N/m
    margin = f109.absolute_stability_margin(
        out["W_s"], out["F_D"] + out["F_I"], out["F_L"], 0.6, gamma_SC=1.32
    )
    assert out["\\eta"] == pytest.approx(margin.lateral_utilisation, abs=5e-5)
    assert out["W_{s,req}"] == pytest.approx(margin.required_weight_N_m, abs=5e-3)
    html = (ROOT / "examples/reporting/on-bottom-stability-dnv-rp-f109.html").read_text(encoding="utf-8")
    assert "<td>0.6073</td>" in html and "<td>1116.15</td>" in html

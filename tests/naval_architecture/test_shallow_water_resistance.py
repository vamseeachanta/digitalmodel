"""Equation checks and model-scale comparisons for the shallow-water screen."""

from math import sqrt, tanh
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture.holtrop_coefficients import G
from digitalmodel.naval_architecture.holtrop_mennen import total_resistance
from digitalmodel.naval_architecture.shallow_water_resistance import (
    _critical_speed,
    shallow_water_resistance,
)
from scripts.reusable import shallow_water_comparison as comparison


def test_tank_coefficients_and_power_balance():
    # Zeng tables 3.1, 3.2, 3.9 and 3.11, h/T 1.80, 0.50 m/s.
    # Check signed discrepancies at the precision of the generated comparison.
    case = comparison.inputs(1.80, 0.50)
    result = shallow_water_resistance(**case)
    assert result["depth_froude_number"] == pytest.approx(0.348, abs=0.0005)
    scale = 0.5 * 998.3091 * 1.575 * 0.50**2 / 1000
    assert result["deep_resistance_n"] == pytest.approx(5.35 * scale)
    for method, difference in (("sursim", -0.330), ("jiang", 0.138)):
        row = result["methods"][method]
        assert row["status"] == "computed"
        assert row["resistance_n"] / scale - 6.28 == pytest.approx(difference, abs=0.0005)
        assert row["effective_power_w"] == pytest.approx(0.50 * row["resistance_n"])
        target = result["deep_effective_power_w"]
        assert row["extra_power_w"] == pytest.approx(row["effective_power_w"] - target)
        equal_speed = 0.50 - row["speed_loss_m_s"]
        assert 0 < equal_speed < 0.50
        assert row["constant_power_speed_m_s"] == pytest.approx(equal_speed)
        check = shallow_water_resistance(**{**case, "speed_m_s": equal_speed})
        assert check["methods"][method]["effective_power_w"] == pytest.approx(target, rel=1e-9)
    assert result["methods"]["lackenby"]["status"] == "not established"


def test_deep_water_is_exactly_the_input_for_every_method():
    # Deepest setting in Zeng pp. 28–29. No measured sinkage required.
    case = comparison.inputs(1.50, 0.60)
    result = shallow_water_resistance(
        deep_water_curve=case["deep_water_curve"], speed_m_s=0.60,
        beam_m=case["beam_m"], draft_m=case["draft_m"], depth_m=case["deep_water_depth_m"],
    )
    assert set(result["methods"]) == {"sursim", "jiang", "lackenby"}
    for row in result["methods"].values():
        assert row["status"] == "deep water"
        assert row["resistance_n"] == case["deep_water_curve"][2][1]
        assert row["effective_power_w"] == result["deep_effective_power_w"]
        assert row["constant_power_speed_m_s"] == 0.60
        assert row["extra_power_w"] == row["speed_loss_m_s"] == 0


def _holtrop_boundary():
    # Algebraic boundary check, not a shallow trial. The hull and trial speed
    # are from Holtrop & Mennen p. 170 via the repository fixture. ITTC 2017
    # p. 10 eq. 3 sets h. At this boundary AM/h² = CM/4. K-1 sets the
    # other curve endpoint, so its power is independently known.
    path = Path(__file__).parents[1] / "fixtures/test_vectors/naval_architecture/holtrop_mennen.yaml"
    hull = yaml.safe_load(path.read_text(encoding="utf-8"))["test_cases"][0]["inputs"]
    speed = hull.pop("speed_ms")
    bt = hull["beam"] * hull["draft"]
    h = 2 * sqrt(bt)
    correction = 0.1242 * (hull["cm"] / 4 - 0.05) + 1 - sqrt(tanh(G * h / speed**2))
    endpoint = speed * (1 + correction)
    return dict(
        deep_water_curve=[(s, total_resistance(**hull, speed_ms=s)) for s in (speed, endpoint)],
        beam_m=hull["beam"], draft_m=hull["draft"], midship_area_m2=bt * hull["cm"],
        speed_m_s=speed, depth_m=h,
    )


def test_lackenby_transfers_power_and_inverts_the_speed_correction():
    case = _holtrop_boundary()
    row = shallow_water_resistance(**case)["methods"]["lackenby"]
    assert row["status"] == "computed"
    endpoint, force = case["deep_water_curve"][-1]
    assert row["effective_power_w"] == pytest.approx(endpoint * force)
    h = case["depth_m"]
    assert row["speed_limit_m_s"] == pytest.approx(sqrt(G * h / 2))
    u = row["constant_power_speed_m_s"]
    delta = u * (0.1242 * (0.98 / 4 - 0.05) + 1 - sqrt(tanh(G * h / u**2)))
    assert row["speed_loss_m_s"] == pytest.approx(delta)
    assert u + delta == pytest.approx(case["speed_m_s"])
    case["speed_m_s"] = endpoint
    assert shallow_water_resistance(**case)["methods"]["lackenby"]["resistance_n"] is None


def test_channel_limit_and_critical_refusal():
    # Rotteveel tables 8.4–8.5, KVLCC2 model in the 9 m basin. Zeng
    # eq. 3.1 gives blockage 0.998*1.27*0.455/(9*1.365).
    critical = _critical_speed(1.365, 1.27, 9.0, 0.998 * 1.27 * 0.455)
    assert critical == pytest.approx(2.70409421)
    case = _holtrop_boundary()
    case["depth_m"] = case["speed_m_s"] ** 2 / G  # Frh = 1
    result = shallow_water_resistance(**case)
    for row in result["methods"].values():
        assert row["status"] == "not established"
        assert "critical" in row["reason"]
        assert row["effective_power_w"] is row["speed_loss_m_s"] is None


def test_curve_coverage_and_missing_inputs_are_reported():
    first = shallow_water_resistance(**comparison.inputs(1.50, 0.40))["methods"]
    assert first["sursim"]["status"] == "partial"
    assert first["sursim"]["speed_loss_m_s"] is None
    assert first["sursim"]["resistance_n"] > 0
    last = shallow_water_resistance(**comparison.inputs(1.50, 0.70))["methods"]["jiang"]
    # Equal power at the last point would require more than the last deep force.
    assert last["status"] == "not established"
    assert last["resistance_n"] is last["speed_loss_m_s"] is None
    missing = _holtrop_boundary()
    missing.pop("midship_area_m2")
    methods = shallow_water_resistance(**missing)["methods"]
    assert "midship_area_m2" in methods["lackenby"]["reason"]
    assert "sinkage" in methods["jiang"]["reason"]


def test_invalid_geometry_and_curves_are_refused():
    case = comparison.inputs(1.80, 0.50)
    curve = case["deep_water_curve"]
    for name, value in (
        ("depth_m", case["draft_m"]),
        ("deep_water_curve", curve[::-1]),
        ("deep_water_curve", curve + curve[-1:]),
        ("speed_m_s", float("nan")),
        ("channel_width_m", case["beam_m"]),
        ("shallow_sinkage_m", case["shallow_sinkage_m"][:-1]),
    ):
        with pytest.raises(ValueError, match=name):
            shallow_water_resistance(**{**case, name: value})


def test_generated_comparisons_track_the_published_tank_points():
    page = comparison.render()
    assert comparison.PAGE.read_text(encoding="utf-8") == page
    # Zeng table 3.9. Keep discrepancies visible at both depths.
    assert "| SURSIM, 1.50, 0.60 | 6.619 | 7.33 | -0.711 |" in page
    assert "| Jiang, 1.80, 0.60 | 6.253 | 6.30 | -0.047 |" in page

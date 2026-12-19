"""Check the FLORIS reference case with and without the isolated solver."""

import json
from importlib.util import find_spec
from pathlib import Path

import pytest

from digitalmodel.wind_energy.power_curve import PowerCurve
from digitalmodel.wind_energy.wake import grid_layout, turbine_speeds
from scripts.integrations import floris_evaluation

REFERENCE = Path(__file__).resolve().parents[2] / "docs/integrations/floris-evaluation.json"


@pytest.fixture(scope="module")
def reference():
    return json.loads(REFERENCE.read_text(encoding="utf-8"))


def test_no_wake_and_native_power_match_packaged_curve(reference):
    curve = PowerCurve.iea_15mw()
    assert reference["floris_version"] == "4.7"
    assert reference["turbine"] == curve.name
    speed = reference["wind_speed_ms"]
    assert speed == 8.0
    for row in reference["cases"]:
        layout = grid_layout(1, 3, row["spacing_d"] * curve.rotor_diameter_m, 0)
        assert row["no_wake_kw"] == pytest.approx(3 * curve.power(speed), abs=0.001)
        u = turbine_speeds(layout, curve, row["wind_from_deg"], speed, "gaussian")
        assert row["native_gaussian_kw"] == pytest.approx(curve.power(u).sum(), abs=0.001)


def test_spacing_wake_and_yaw_controls(reference):
    cases = {(r["spacing_d"], r["wind_from_deg"]): r for r in reference["cases"]}
    assert len(cases) == len(reference["cases"]) == 4
    assert cases[5, 270]["baseline_kw"] < cases[7, 270]["baseline_kw"]
    for spacing in (5, 7):
        across = cases[spacing, 0]
        assert across["yaw_deg"] == [0, 0, 0]
        assert across["steered_rotor_speed_ms"] == [reference["wind_speed_ms"]] * 3
        assert across["baseline_kw"] == across["steered_kw"] == across["no_wake_kw"]
        along = cases[spacing, 270]
        upstream, middle, downstream = along["baseline_turbine_kw"]
        assert upstream == pytest.approx(along["no_wake_kw"] / 3)
        assert 0 < middle < upstream and 0 < downstream < upstream
        assert 0 < along["yaw_deg"][0] <= 25 and along["yaw_deg"][-1] == 0
        assert 0 < along["steered_rotor_speed_ms"][1] < reference["wind_speed_ms"]
        assert along["steered_turbine_kw"][0] < upstream
        assert along["baseline_kw"] < along["steered_kw"] < along["no_wake_kw"]


def test_power_balance_and_loss_denominators(reference):
    for row in reference["cases"]:
        for mode in ("baseline", "steered"):
            assert sum(row[f"{mode}_turbine_kw"]) == pytest.approx(row[f"{mode}_kw"], abs=0.002)
        loss = 100 * (1 - row["baseline_kw"] / row["no_wake_kw"])
        gain = 100 * (row["steered_kw"] / row["baseline_kw"] - 1)
        assert row["wake_loss_pct"] == pytest.approx(loss, abs=0.001)
        assert row["yaw_gain_pct"] == pytest.approx(gain, abs=0.001)


@pytest.mark.skipif(find_spec("floris") is None, reason="requires isolated FLORIS environment")
def test_floris_reproduces_reference(reference):
    assert floris_evaluation.evaluate() == reference

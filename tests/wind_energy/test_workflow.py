"""End-to-end test of the bottom-up wind farm workflow on the packaged case.

The stored result (examples/wind_energy/fixed_bottom_reference_results.json)
is what the website article quotes; this test keeps the two in step.
"""

from __future__ import annotations

import json
from pathlib import Path

import pytest

from digitalmodel.wind_energy.workflow import load_config, load_metocean, run

GOLDEN = Path(__file__).resolve().parents[2] / "examples" / "wind_energy" / "fixed_bottom_reference_results.json"


@pytest.fixture(scope="module")
def result():
    return run(load_config())


def test_metocean_file_is_the_documented_year():
    met = load_metocean("ndbc_44008_2023_hourly.csv.gz")
    assert met["time"].size == 8760
    assert met["time"][0].startswith("2023-01-01T00")


def test_matches_stored_result(result):
    gold = json.loads(GOLDEN.read_text())
    for path in [("energy", "net_cf"), ("energy", "gross_cf"), ("energy", "total_loss_pct"),
                 ("resource", "mean_speed_hub_ms"), ("foundation", "mass_t"), ("foundation", "diameter_m"),
                 ("cost", "total_usd_per_kw"), ("lcoe", "fcr_usd_per_mwh")]:
        a, b = result, gold
        for k in path:
            a, b = a[k], b[k]
        assert a == pytest.approx(b, rel=1e-6), path
    assert result["installation"]["vessel_days"] == gold["installation"]["vessel_days"]


def test_energy_chain_is_consistent(result):
    e = result["energy"]
    wake = e["wakes"][e["main_wake_model"]]["wake_loss_pct"] / 100
    other = e["other_loss_pct"] / 100
    assert e["net_cf"] == pytest.approx(e["gross_cf"] * (1 - wake) * (1 - other), rel=1e-3)
    assert 0.0 < wake < 0.12
    assert 0.40 < e["net_cf"] < 0.52  # NREL 2024 reference: 49.0% net at 9.05 m/s


def test_cost_lines_sum_and_are_labelled(result):
    c = result["cost"]
    assert sum(x["usd"] for x in c["lines"]) == pytest.approx(c["total_usd"])
    assert all(x["basis"] in {"bottom-up", "allowance", "fraction of hard cost"} for x in c["lines"])
    assert 0.15 < c["bottom_up_share"] < 0.5


def test_installation_waits_on_weather(result):
    for op in result["installation"]["campaign"]:
        assert op["waiting_hours"] > 0
        assert op["elapsed_days"] * 24 == pytest.approx(
            op["working_hours"] + op["port_transit_hours"] + op["waiting_hours"], abs=1)

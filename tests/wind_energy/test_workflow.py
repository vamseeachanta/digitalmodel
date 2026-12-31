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


@pytest.mark.parametrize("basis", ["reference", "quantities", "multiyear"])
def test_stored_peak_shear(basis):
    # Airy depth integrals as in test_waves_depth_quadrature_6375, with
    # Wheeler factor (1 + H cos(theta)/(2d)) at each of the 144 phases.
    path = GOLDEN.with_name(f"fixed_bottom_{basis}_results.json")
    cases = json.loads(path.read_text())["foundation"]["load"]["cases"]
    for name, (peak, phase) in [
        ("E-2 extreme turbulence + 50-year wave", (10054.100599, 315.0)),
        ("E-3 extreme gust + 1-year wave", (8698.870829, 305.0)),
    ]:
        wave = cases[name]["wave"]
        assert wave["base_shear_kn"] == pytest.approx(peak, abs=1e-5)
        assert wave["shear_phase_deg"] == pytest.approx(phase)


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


QUANTITIES = GOLDEN.with_name("fixed_bottom_quantities_results.json")


@pytest.fixture(scope="module")
def quantities():
    return run(load_config(), cost_basis="quantities")


def test_quantities_basis_matches_stored_result(quantities):
    gold = json.loads(QUANTITIES.read_text())
    for path in [("cost", "total_usd_per_kw"), ("cost", "bottom_up_share"), ("lcoe", "fcr_usd_per_mwh"),
                 ("installation", "port_months")]:
        a, b = quantities, gold
        for k in path:
            a, b = a[k], b[k]
        assert a == pytest.approx(b, rel=1e-6), path
    assert quantities["cost_basis"]["name"] == "quantities"


def test_quantities_basis_raises_the_share_and_leaves_energy_alone(result, quantities):
    assert quantities["energy"] == result["energy"]
    assert quantities["foundation"]["mass_t"] == result["foundation"]["mass_t"]
    assert result["cost"]["bottom_up_share"] == pytest.approx(0.2917, abs=5e-5)
    assert quantities["cost"]["bottom_up_share"] == pytest.approx(0.3181, abs=5e-5)
    assert quantities["cost"]["total_usd_per_kw"] == pytest.approx(4878.9, abs=0.1)
    assert quantities["lcoe"]["fcr_usd_per_mwh"] == pytest.approx(114.5, abs=0.05)
    assert "cost_basis" not in result  # the reference output keeps its published form


def test_installation_is_compared_with_the_published_breakdown(quantities):
    """The gap to the NREL installation cost is reported, not closed."""
    inst = quantities["installation"]
    d = inst["comparison"]
    assert quantities["cost"]["groups_usd_per_kw"]["installation"] == pytest.approx(406.5, abs=0.1)
    assert d["published_total_usd_per_kw"] == 830
    assert d["difference_usd_per_kw"] == pytest.approx(-431.9, abs=0.1)
    vessel = sum(x["vessel_time_usd_per_kw"] for x in d["components"])
    assert vessel + d["mobilisation_usd_per_kw"] + sum(d["other_lines_usd_per_kw"].values()) == pytest.approx(
        d["total_usd_per_kw"])
    assert inst["port_months"] == pytest.approx(sum(c["elapsed_days"] for c in inst["campaign"]) / (365 / 12), abs=1e-3)
    assert inst["not_priced"]


def test_foundation_counts_interpolated_generation(monkeypatch):
    import numpy as np
    from digitalmodel.wind_energy import workflow

    # Report turbine, two hours at 4 m/s. Linear interpolation gives
    # 200 * (4 - 3) / (5 - 3) = 100 kW per hour, or 200 kWh.
    curve = workflow.PowerCurve([3, 5, 10, 15, 25], [0, 200, 1500, 2000, 2000], [0.8] * 5, 80, 80)
    wind = np.array([3, 4, 4, 26])
    assert curve.power(wind).sum() == 200
    monkeypatch.setattr(workflow.PowerCurve, "iea_15mw", lambda: curve)
    monkeypatch.setattr(workflow, "_hourly_hub_wind", lambda *args: wind)
    cfg = load_config()
    cfg["losses"]["availability"] = 0.0
    cfg["farm"].update(rows=1, columns=1)

    class FoundationReached(Exception):
        pass

    def check_hours(support, checks, hs, tp, running, diameters):
        assert running.tolist() == [0, 1, 1, 0]
        raise FoundationReached

    monkeypatch.setattr(workflow, "size_tapered_monopile", check_hours)
    with pytest.raises(FoundationReached):
        run(cfg, cost_basis="foundation")

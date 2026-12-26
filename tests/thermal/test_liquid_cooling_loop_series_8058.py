"""Header, CDU and quick-disconnect losses in series with the branches (#8058).

The caller states the series piping (supply and return headers, CDU piping) as
segments that carry the total flow, and each rated component loss (CDU, quick
disconnects) as a pressure drop at a rated flow. Comparators: an independent
Colebrook-White solve and Darcy-Weisbach for the segments, and the square law
dp = dp_rated (Q / Q_rated)^2 for the rated losses, worked in this file.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.thermal.liquid_cooling_loop import liquid_cooling_loop_screen, water_properties


def _colebrook(re: float, rel: float) -> float:
    if re < 2300.0:
        return 64.0 / re
    x = 8.0
    for _ in range(200):
        x = -2.0 * math.log10(rel / 3.7 + 2.51 * x / re)
    return 1.0 / x**2


def _segment_dp(q, length, d, rough, k, rho, mu):
    v = q / (math.pi * d * d / 4.0)
    f = _colebrook(rho * v * d / mu, rough / d)
    return (f * length / d + k) * rho * v * v / 2.0


BASE = dict(it_load_kw=100.0, coolant="water", supply_temp_c=30.0, target_dt_c=10.0,
            branch_segments=[[{"length_m": 12.0, "diameter_m": 0.0254, "roughness_m": 1.5e-6}]],
            k_factors=[4.0])
HEADER = [{"length_m": 20.0, "diameter_m": 0.05, "roughness_m": 4.5e-5},
          {"length_m": 20.0, "diameter_m": 0.05, "roughness_m": 4.5e-5}]
RATED = [{"name": "CDU", "pressure_drop_kpa": 40.0, "rated_flow_lpm": 200.0, "source": "caller datasheet"},
         {"name": "quick disconnect pair", "pressure_drop_kpa": 7.0, "rated_flow_lpm": 100.0,
          "source": "caller datasheet"}]


def test_series_segments_and_rated_losses_add_to_the_branch_drop():
    plain = liquid_cooling_loop_screen(**BASE)
    r = liquid_cooling_loop_screen(**BASE, series_segments=HEADER, series_k_factors=[2.5, 1.0],
                                   rated_losses=RATED)
    p = water_properties(35.0)
    rho, mu = p["density_kg_m3"], p["dynamic_viscosity_pa_s"]
    q = r["flow"]["total_lpm"] / 60000.0
    series = (_segment_dp(q, 20.0, 0.05, 4.5e-5, 2.5, rho, mu)
              + _segment_dp(q, 20.0, 0.05, 4.5e-5, 1.0, rho, mu)) / 1000.0
    q_lpm = r["flow"]["total_lpm"]
    cdu = 40.0 * (q_lpm / 200.0) ** 2
    qd = 7.0 * (q_lpm / 100.0) ** 2
    h = r["hydraulics"]
    assert h["branch_pressure_drop_kpa"] == pytest.approx(plain["hydraulics"]["loop_pressure_drop_kpa"], rel=1e-12)
    assert h["series_pressure_drop_kpa"] == pytest.approx(series, rel=1e-6)
    assert [x["pressure_drop_kpa"] for x in h["rated_losses"]] == pytest.approx([cdu, qd], rel=1e-12)
    assert h["rated_losses"][0]["source"] == "caller datasheet"
    assert h["loop_pressure_drop_kpa"] == pytest.approx(
        h["branch_pressure_drop_kpa"] + series + cdu + qd, rel=1e-6)
    assert not any("header, CDU and quick-disconnect" in x for x in r["not_established"])
    assert any("square of the flow" in x for x in r["assumptions"])


def test_pump_operating_point_includes_the_series_losses():
    extra = dict(series_segments=HEADER, series_k_factors=[2.5, 1.0], rated_losses=RATED)
    need = liquid_cooling_loop_screen(**BASE, **extra)
    dp_need = need["hydraulics"]["loop_pressure_drop_kpa"]
    curve = [(0.0, 3.0 * dp_need), (400.0, 0.0)]
    op = liquid_cooling_loop_screen(**BASE, **extra, pump_curve=curve)["pump"]
    at_op = liquid_cooling_loop_screen(
        **{**BASE, "it_load_kw": 100.0 * op["flow_lpm"] / need["flow"]["total_lpm"]}, **extra)
    assert at_op["hydraulics"]["loop_pressure_drop_kpa"] == pytest.approx(op["pressure_kpa"], rel=1e-6)


def test_without_series_inputs_the_output_is_unchanged():
    r = liquid_cooling_loop_screen(**BASE)
    assert "series_pressure_drop_kpa" not in r["hydraulics"]
    assert "rated_losses" not in r["hydraulics"]
    assert "assumptions" not in r
    assert "header, CDU and quick-disconnect pressure losses (not modelled)" in r["not_established"]


def test_series_segments_alone_leave_rated_losses_not_established():
    r = liquid_cooling_loop_screen(**BASE, series_segments=HEADER[:1], series_k_factors=0.0)
    assert r["hydraulics"]["rated_losses"] == []
    joined = " ".join(r["not_established"])
    assert "CDU and quick-disconnect" in joined and "rated_losses" in joined


@pytest.mark.parametrize("extra", [
    dict(series_segments=[]),
    dict(series_segments="pipe"),
    dict(series_segments=HEADER, series_k_factors=[1.0]),
    dict(series_segments=HEADER, series_k_factors=-1.0),
    dict(series_segments=[{"length_m": 1.0, "diameter_m": 0.0, "roughness_m": 0.0}]),
    dict(rated_losses=[{"name": "CDU", "pressure_drop_kpa": -1.0, "rated_flow_lpm": 100.0, "source": "x"}]),
    dict(rated_losses=[{"name": "CDU", "pressure_drop_kpa": 10.0, "rated_flow_lpm": 0.0, "source": "x"}]),
    dict(rated_losses=[{"name": "CDU", "pressure_drop_kpa": float("nan"), "rated_flow_lpm": 100.0,
                        "source": "x"}]),
    dict(rated_losses=[{"name": "CDU", "pressure_drop_kpa": 10.0, "rated_flow_lpm": 100.0}]),
    dict(rated_losses=[{"name": "", "pressure_drop_kpa": 10.0, "rated_flow_lpm": 100.0, "source": "x"}]),
    dict(rated_losses={"name": "CDU"}),
    dict(series_k_factors=1.0),
])
def test_bad_series_inputs_are_refused(extra):
    with pytest.raises(ValueError):
        liquid_cooling_loop_screen(**BASE, **extra)

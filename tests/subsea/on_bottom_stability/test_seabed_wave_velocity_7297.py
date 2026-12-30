"""Seabed wave velocity of each on-bottom stability hydrodynamic set (#7297, slice 9).

Comparators (tolerances fixed before the run):

- ``cross-solver``: an independent adaptive-quadrature implementation in this
  file (JONSWAP normalised to Hs^2/16 over the full band, dispersion by root
  finding, ``G = omega / sinh(k h)``) agrees to 1e-4 relative.
- ``closed-form``: in shallow water ``G -> sqrt(g / h)``, so
  ``Us -> 2 sqrt(m0 g / h) = (Hs / 2) sqrt(g / h)``; within 3 % where the
  whole spectrum is shallow.
- ``conservation``: ``Us`` falls with water depth at a fixed sea state.

Sea-state inputs are the cited rows of ``data/regional_metocean``: Hywind
Buchan Deep Metocean Design Basis RE2014-002 Rev 2 Table 3.8, 100-year Hs
13.8 m with associated mean Tp 16.5 s (basis ``assumed``); API Bulletin
2INT-MET (May 2007) Table 4.5.1-1A, Western Gulf of Mexico, 100-year Hs
13.1 m, Tp 15.1 s.
"""

import math

import pytest
from scipy.integrate import quad
from scipy.optimize import brentq

from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    NOT_ESTABLISHED,
    evaluate_case,
    expand_cases,
    hydrodynamic_input_sets,
    seabed_wave_velocity,
)

G = 9.80665
PIPES = [{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}]
DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]


def _independent_us(hs, tp, h, cutoff=10):
    """Us and Tu at the seabed by adaptive quadrature (no shared code)."""
    phi = tp / math.sqrt(hs)
    gamma = 5.0 if phi <= 3.6 else 1.0 if phi >= 5.0 else math.exp(5.75 - 1.15 * phi)
    wp = 2 * math.pi / tp

    def shape(w):
        sigma = 0.07 if w <= wp else 0.09
        return (w**-5 * math.exp(-1.25 * (wp / w) ** 4)
                * gamma ** math.exp(-0.5 * ((w - wp) / (sigma * wp)) ** 2))

    scale = hs**2 / 16 / quad(shape, 0.05 * wp, 50 * wp, limit=400, points=[wp])[0]

    def k(w):
        return brentq(lambda kk: w * w - G * kk * math.tanh(kk * h), 1e-9, w * w / G * 10 + 10)

    def moment(n):
        return quad(lambda w: w**n * scale * shape(w) * (w / math.sinh(k(w) * h)) ** 2,
                    0.05 * wp, cutoff * wp, limit=400, points=[wp])[0]

    m0, m2 = moment(0), moment(2)
    return 2 * math.sqrt(m0), 2 * math.pi * math.sqrt(m0 / m2)


def _buchan(depth):
    return hydrodynamic_input_sets(["north_sea_buchan_deep"], return_periods_years=[100],
                                   water_depths_m=[depth])[0]


def test_buchan_deep_120_m_matches_an_independent_integration():
    s = _buchan(120)
    v = s["seabed_wave_velocity_m_s"]
    assert v["inputs"] == {"hs_m": 13.8, "tp_s": 16.5, "tp_key": "tp_associated_mean_s",
                           "water_depth_m": 120.0}
    us, tu = _independent_us(13.8, 16.5, 120.0)
    assert v["value"] == pytest.approx(us, rel=1e-4)
    assert v["tu_s"] == pytest.approx(tu, rel=1e-4)
    assert v["value"] == pytest.approx(0.712, abs=5e-4)
    assert v["unit"] == "m/s"
    assert v["elevation"] == "seabed (z = 0)"
    # phi = 16.5 / sqrt(13.8) = 4.44, so gamma = exp(5.75 - 1.15 phi) = 1.90.
    assert v["gamma"] == pytest.approx(math.exp(5.75 - 1.15 * 16.5 / math.sqrt(13.8)))


@pytest.mark.parametrize("hs,tp,h", [(1.0, 30.0, 5.0), (0.5, 40.0, 3.0)])
def test_shallow_water_limit(hs, tp, h):
    v = seabed_wave_velocity({"value": hs}, {"value": tp}, h)
    assert v["value"] == pytest.approx(hs / 2 * math.sqrt(G / h), rel=0.03)


@pytest.mark.parametrize("hs,tp,h", [(0.2, 20.0, 1.0), (0.5, 40.0, 3.0)])
def test_shallow_water_moments_match_wide_band_quadrature(hs, tp, h):
    us, tu = _independent_us(hs, tp, h, cutoff=80)
    v = seabed_wave_velocity({"value": hs}, {"value": tp}, h)
    assert v["tu_s"] == pytest.approx(tu, rel=1e-4)
    assert v["value"] == pytest.approx(us, rel=1e-4)


def test_f105_clause_attribution_is_assumed():
    v = seabed_wave_velocity({"value": 0.2}, {"value": 20.0}, 1.0)
    for key in ("method", "reason"):
        assert "F105 Sec. 3.4 assumed" in v[key]


def test_velocity_falls_with_depth():
    values = [seabed_wave_velocity({"value": 13.8}, {"value": 16.5}, h)["value"]
              for h in (60.0, 120.0, 240.0, 1500.0)]
    assert values == sorted(values, reverse=True)
    assert values[-1] < 1e-4  # 1500 m: the sea state does not reach the seabed


def test_missing_sea_state_keeps_the_gap_with_its_reason():
    s = hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                water_depths_m=[200])[0]
    v = s["seabed_wave_velocity_m_s"]
    assert v["value"] == NOT_ESTABLISHED
    assert v["reason"].startswith(f"{NOT_ESTABLISHED}: seabed wave velocity; Hs and Tp")
    assert "1000" in v["reason"]  # the region's water-depth gate travels with it
    assert "tu_s" not in v


def test_one_missing_input_is_named():
    v = seabed_wave_velocity({"value": 5.0}, {"value": NOT_ESTABLISHED, "reason": "no Tp"},
                             50.0)
    assert v["value"] == NOT_ESTABLISHED
    assert "Tp not established (no Tp)" in v["reason"]


def test_zero_velocity_leaves_the_period_not_established():
    v = seabed_wave_velocity({"value": 0.0}, {"value": 8.0}, 50.0)
    assert v["value"] == 0.0
    assert v["tu_s"].startswith(NOT_ESTABLISHED)


def test_velocity_travels_into_the_case_and_stays_a_gap():
    sets = [_buchan(120)]
    cases = expand_cases(
        pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"], peak_load_sets=LOADS,
        friction_coefficients={"sand_rock": 0.6}, table="3-6", hydrodynamic_sets=sets,
        **DENSITIES,
    )
    hset = cases[0]["environment"]["hydrodynamic_set"]
    assert hset["seabed_wave_velocity_m_s"]["value"] == pytest.approx(0.712, abs=5e-4)
    result = evaluate_case(cases[0])
    assert result["status"] == "incomplete"
    assert any("not used in the peak loads" in gap for gap in result["gaps"])

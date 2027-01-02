"""Jetted clay uplift resistance, DNV-RP-F110 (October 2007) Table B-8 (#7717).

Assumed model, TO CONFIRM against a second public source.
Comparators are hand expansions of F110 Eq. (B.31) to (B.33) and of the
Table B-8 jetting row (p. 54): Rlocal = eta Nc (su/s'v) g Hcons D and
Rglobal = g Hcons (D + (su/s'v) Hcons), R = min, eta in [0.55, 0.80] and
su/s'v in [0.22, 0.26].
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.pipeline.uplift_resistance import jetted_clay_uplift

BASE = dict(
    pipe_outer_diameter_m=0.5,
    cover_height_m=1.0,
    submerged_unit_weight_n_per_m3=6000.0,
    roughness=0.0,
    trench_width_m=1.5,
    fluidised_height_m=1.5,
    consolidation_coefficient_m2_per_year=0.75,
    time_years=1.0,
    wall_friction_angle_deg=25.0,
)


def _hand(time_years=1.0, k_gamma=2.0):
    d, h, g, b, ht, cv, phi = 0.5, 1.0, 6000.0, 1.5, 1.5, 0.75, math.radians(25.0)
    h_prime = min(math.sqrt(k_gamma * cv * time_years), ht)          # Eq. (B.31)
    k0 = 1.0 - math.sin(phi)
    hcons = max((1.0 - k0 * math.tan(phi) * (ht - d / 2.0) / b) * h_prime, 0.0)  # (B.33)
    nc = 2.0 * math.pi * (1.0 + math.atan((h + d / 2.0) / d) / 3.0)  # Eq. (B.23), r = 0
    out = {}
    for end, eta, ratio in (("low", 0.55, 0.22), ("high", 0.80, 0.26)):
        local = eta * nc * ratio * g * hcons * d
        glob = g * hcons * (d + ratio * hcons)
        out[end] = (local, glob)
    return h_prime, hcons, nc, out


def test_one_year_matches_hand_expansion():
    res = jetted_clay_uplift(**BASE)
    h_prime, hcons, nc, ends = _hand()
    assert res["status"] == "established"
    assert res["consolidated_height_m"] == pytest.approx(h_prime, rel=1e-12)
    assert res["consolidation_stress_height_m"] == pytest.approx(hcons, rel=1e-12)
    assert res["bearing_factor_nc"] == pytest.approx(nc, rel=1e-12)
    assert res["consolidation_time_years"] == pytest.approx(1.5**2 / (2.0 * 0.75), rel=1e-12)
    for end, (local, glob) in ends.items():
        assert res["local_n_per_m"][end] == pytest.approx(local, rel=1e-12)
        assert res["global_n_per_m"][end] == pytest.approx(glob, rel=1e-12)
        assert res["governing"][end]["n_per_m"] == pytest.approx(min(local, glob), rel=1e-12)
    # spot values of the hand case: H' = sqrt(1.5) m, Hcons = 0.94996 m
    assert h_prime == pytest.approx(1.224745, abs=1e-6)
    assert hcons == pytest.approx(0.949955, abs=1e-6)


def test_consolidation_complete_caps_h_prime_at_fluidised_height():
    res = jetted_clay_uplift(**{**BASE, "time_years": 5.0})
    assert res["consolidated_height_m"] == pytest.approx(1.5, rel=1e-12)
    assert res["consolidation_complete"] is True
    _, hcons, _, _ = _hand(time_years=5.0)
    assert res["consolidation_stress_height_m"] == pytest.approx(hcons, rel=1e-12)


def test_immediately_after_jetting_resistance_is_zero():
    # F110 B.4.2.3: no upheaval resistance in jetted clay right after installation.
    res = jetted_clay_uplift(**{**BASE, "time_years": 0.0})
    assert res["governing"]["low"]["n_per_m"] == 0.0
    assert res["governing"]["high"]["n_per_m"] == 0.0


def test_narrow_deep_trench_clips_hcons_at_zero():
    res = jetted_clay_uplift(**{**BASE, "trench_width_m": 0.2, "fluidised_height_m": 3.0,
                                "cover_height_m": 2.0})
    assert res["consolidation_stress_height_m"] == 0.0
    assert res["governing"]["low"]["n_per_m"] == 0.0


def test_outside_h_over_d_range_is_not_established():
    res = jetted_clay_uplift(**{**BASE, "cover_height_m": 0.4})
    assert res["status"] == "not established"
    assert "1 < H/D < 8" in res["reason"]


def test_gamma_outside_table_range_is_warned():
    res = jetted_clay_uplift(**{**BASE, "submerged_unit_weight_n_per_m3": 9000.0})
    assert any("gamma'" in w for w in res["warnings"])


def test_b33_validity_condition_is_reported_not_checked():
    res = jetted_clay_uplift(**BASE)
    assert "B.33" in res["hcons_condition"]


@pytest.mark.parametrize("key, bad", [
    ("trench_width_m", 0.0),
    ("consolidation_coefficient_m2_per_year", -1.0),
    ("time_years", float("nan")),
    ("wall_friction_angle_deg", 90.0),
    ("roughness", 1.5),
])
def test_bad_inputs_raise(key, bad):
    with pytest.raises(ValueError):
        jetted_clay_uplift(**{**BASE, key: bad})

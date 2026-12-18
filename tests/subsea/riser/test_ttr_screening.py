"""#3947 first slice: top-tensioned riser static screen kernel.

Comparators use ``math`` only and do not import the code under test:

* weight chain: Archimedes' principle on annular steel, contents and displaced water;
* beam limits: rigid tilt ``X/L`` (zero moment) and the taut-string end slope ``wL/(2T)``;
* stroke geometry: ``sqrt(L^2 + X^2) - L``.

All inputs are synthetic screening values (assumed), SI units.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.riser.ttr_screening import screen_ttr

G = 9.80665  # m/s^2, standard acceleration of gravity
# Generic 10.75 in x 0.797 in outer casing class, assumed values.
OD = 0.27305  # m
WT = 0.020244  # m
TUBING = ((0.1143, 0.00688),)  # 4.5 in x 0.271 in class tubing, assumed
CASE = dict(
    length_m=1500.0,
    outer_diameter_m=OD,
    wall_thickness_m=WT,
    inner_strings=TUBING,
    steel_density_kg_m3=7850.0,
    youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=800.0,
    seawater_density_kg_m3=1025.0,
    top_offset_m=0.0,
    current_load_n_per_m=0.0,
    minimum_tension_factor=1.3,
    stroke_capacity_m=7.5,
)


def _annulus(od: float, wt: float) -> float:
    return math.pi / 4.0 * (od**2 - (od - 2.0 * wt) ** 2)


def _hand_submerged_weight() -> float:
    steel = _annulus(OD, WT) + sum(_annulus(d, t) for d, t in TUBING)
    bore = math.pi / 4.0 * (OD - 2.0 * WT) ** 2
    contents = bore - sum(_annulus(d, t) for d, t in TUBING)
    displaced = math.pi / 4.0 * OD**2
    return G * (7850.0 * steel + 800.0 * contents - 1025.0 * displaced)


def test_weight_chain_matches_archimedes_hand_calculation():
    r = screen_ttr(tension_factor=1.4, **CASE)
    w = _hand_submerged_weight()
    assert r.submerged_weight_n_per_m == pytest.approx(w, rel=1e-12)
    assert r.total_submerged_weight_n == pytest.approx(w * 1500.0, rel=1e-12)
    # 10.75 in casing with tubing and oil contents: about 1.14 kN/m submerged
    assert 1100.0 < w < 1200.0


def test_tension_factor_and_effective_tension_chain():
    r = screen_ttr(tension_factor=1.4, **CASE)
    total = _hand_submerged_weight() * 1500.0
    assert r.top_tension_n == pytest.approx(1.4 * total, rel=1e-12)
    assert r.base_tension_n == pytest.approx(0.4 * total, rel=1e-12)
    assert r.tension_factor == pytest.approx(1.4, rel=1e-12)
    assert r.effective_tension_n[0] == pytest.approx(r.base_tension_n, rel=1e-12)
    assert r.effective_tension_n[-1] == pytest.approx(r.top_tension_n, rel=1e-12)
    assert r.tension_factor_within_criterion and r.base_tension_positive


def test_top_tension_input_gives_the_same_tension_factor():
    total = _hand_submerged_weight() * 1500.0
    r = screen_ttr(top_tension_n=1.2 * total, **CASE)
    assert r.tension_factor == pytest.approx(1.2, rel=1e-12)
    assert not r.tension_factor_within_criterion  # 1.2 < 1.3 minimum input


def test_exactly_one_tension_input_is_required():
    with pytest.raises(ValueError, match="exactly one"):
        screen_ttr(**CASE)
    with pytest.raises(ValueError, match="exactly one"):
        screen_ttr(top_tension_n=1.0e6, tension_factor=1.4, **CASE)


def test_non_positive_base_tension_is_refused():
    with pytest.raises(ValueError, match="base effective tension"):
        screen_ttr(tension_factor=1.0, **CASE)
    with pytest.raises(ValueError, match="base effective tension"):
        screen_ttr(tension_factor=0.9, **CASE)


def test_invalid_section_is_refused():
    with pytest.raises(ValueError, match="wall"):
        screen_ttr(tension_factor=1.4, **{**CASE, "wall_thickness_m": OD / 2.0})
    with pytest.raises(ValueError, match="inner string"):
        screen_ttr(tension_factor=1.4, **{**CASE, "inner_strings": ((OD, 0.01),)})


def test_offset_only_is_rigid_tilt_without_moment():
    r = screen_ttr(tension_factor=1.4, **{**CASE, "top_offset_m": 75.0})
    assert r.response.angle_lower_rad == pytest.approx(75.0 / 1500.0, rel=1e-9)
    assert r.response.angle_upper_rad == pytest.approx(75.0 / 1500.0, rel=1e-9)
    assert r.response.max_bending_moment_nm == pytest.approx(0.0, abs=1.0)


def test_current_end_slope_approaches_taut_string_limit():
    q = 200.0  # N/m uniform drag, assumed
    r = screen_ttr(tension_factor=1.6, **{**CASE, "current_load_n_per_m": q})
    t_base = 0.6 * _hand_submerged_weight() * 1500.0
    string = q * 1500.0 / (2.0 * t_base)
    # beam correction is -q/(kT), k = sqrt(T/EI): a fraction 2/(kL) of the string slope
    ei = 207.0e9 * math.pi / 64.0 * (OD**4 - (OD - 2.0 * WT) ** 4)
    k = math.sqrt(t_base / ei)
    assert r.response.angle_lower_rad == pytest.approx(string, rel=2.5 / (k * 1500.0))
    assert r.response.angle_lower_rad < string
    assert r.response.angle_lower_rad == pytest.approx(string - q / (k * t_base), rel=1e-6)
    assert r.screening_tension_n == pytest.approx(t_base, rel=1e-12)


def test_geometric_stroke_matches_hypotenuse_closed_form():
    for x in (0.0, 15.0, 75.0, 150.0):
        r = screen_ttr(tension_factor=1.4, **{**CASE, "top_offset_m": x})
        assert r.geometric_stroke_m == pytest.approx(math.hypot(1500.0, x) - 1500.0, rel=1e-12, abs=1e-15)
    r = screen_ttr(tension_factor=1.4, **{**CASE, "top_offset_m": 75.0})
    assert r.geometric_stroke_m == pytest.approx(1.873830, rel=1e-6)
    assert r.geometric_stroke_ratio == pytest.approx(1.873830 / 7.5, rel=1e-6)


def test_tiny_offset_stroke_has_no_cancellation():
    r = screen_ttr(tension_factor=1.4, **{**CASE, "top_offset_m": 1.0e-4})
    assert r.geometric_stroke_m == pytest.approx(1.0e-8 / 3000.0, rel=1e-9)


def test_unestablished_items_are_named():
    r = screen_ttr(tension_factor=1.4, **CASE)
    text = " ".join(r.not_established).lower()
    for item in ("elastic stretch", "stress joint", "pressure", "dynamic tensioner",
                 "keel-joint", "viv", "fatigue"):
        assert item in text

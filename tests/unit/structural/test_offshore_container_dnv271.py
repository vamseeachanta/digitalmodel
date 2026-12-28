"""Invariant + citation tests for the DNV 2.7-1 offshore-container model."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.structural.offshore_container.dnv_2_7_1 import (
    SHS,
    DesignFactors,
    allowable_stress,
    factor_citations,
    sling_angle_to_vertical,
    utilization,
)

BASE_LIFT = 0.5 * math.hypot(6.0, 2.5)  # gives v = 45 deg


def test_shs_section_props():
    sec = SHS.from_mm(150, 10)
    bi = 0.130
    assert sec.area == pytest.approx(0.150 ** 2 - bi ** 2)
    assert sec.modulus == pytest.approx(sec.inertia / 0.075)


def test_sling_angle_to_vertical_45():
    half_diag = 0.5 * math.hypot(4.0, 4.0)
    v = sling_angle_to_vertical(4.0, 4.0, half_diag)  # lift = half-diagonal
    assert math.degrees(v) == pytest.approx(45.0)


def test_allowable_is_085_of_yield():
    # DNV §4.2.1: sigma_e <= 0.85 * Re (no separate material factor)
    f = DesignFactors()
    assert allowable_stress(355e6, f) == pytest.approx(0.85 * 355e6)


def test_dnv_factor_values():
    f = DesignFactors()
    assert f.structure_load_factor == 2.5
    assert f.padeye_load_factor == 3.0
    assert f.usage_factor == 0.85


def test_FL_is_2p5_R_g():
    u = utilization(6.0, 2.5, BASE_LIFT, 25_000, SHS.from_mm(250, 12))
    assert u.FL_kN == pytest.approx(2.5 * 25_000 * 9.80665 / 1e3, rel=1e-6)


def test_util_increases_with_rating():
    sec = SHS.from_mm(250, 12)
    low = utilization(6.0, 2.5, BASE_LIFT, 10_000, sec).governing
    high = utilization(6.0, 2.5, BASE_LIFT, 30_000, sec).governing
    assert high > low


def test_steeper_sling_reduces_padeye_and_toprail():
    sec = SHS.from_mm(250, 12)
    half_diag = 0.5 * math.hypot(6.0, 2.5)
    shallow = utilization(6.0, 2.5, half_diag / math.tan(math.radians(60)), 25_000, sec)
    steep = utilization(6.0, 2.5, half_diag / math.tan(math.radians(20)), 25_000, sec)
    # smaller angle to vertical (steeper) -> less inward pull and lower RSL
    assert steep.top_rail < shallow.top_rail
    assert steep.pad_eye < shallow.pad_eye


def test_floor_is_angle_independent():
    sec = SHS.from_mm(250, 12)
    half_diag = 0.5 * math.hypot(6.0, 2.5)
    a = utilization(6.0, 2.5, half_diag / math.tan(math.radians(50)), 25_000, sec)
    b = utilization(6.0, 2.5, half_diag / math.tan(math.radians(30)), 25_000, sec)
    assert a.floor == pytest.approx(b.floor)


@pytest.mark.parametrize("field", DesignFactors.__dataclass_fields__)
def test_factors_require_finite_real_scalars(field):
    for invalid in (
        True, np.bool_(True), np.ma.masked, np.ma.masked_all((2, 1)), math.nan,
        math.inf, None, timedelta(days=1), datetime(2026, 1, 1), np.timedelta64(1, "D"),
        np.datetime64("2026-01-01"), 1j, np.complex128(1), "", "bad",
    ):
        with pytest.raises((TypeError, ValueError), match=field):
            DesignFactors(**{field: invalid})
    factors = DesignFactors(**{field: np.int32(1)})
    assert type(getattr(factors, field)) is float


@pytest.mark.parametrize("load_factor,tare", [(2.5, 25), (0.5, 0.75)])
def test_negative_internal_load_is_refused(load_factor, tare):
    # Fi = (load factor - T/R) R g. Even a valid T/R can exceed a custom factor.
    with pytest.raises(ValueError, match="tare_fraction"):
        DesignFactors(structure_load_factor=load_factor, tare_fraction=tare)


def test_floor_load_boundary_and_report_overload():
    section = SHS.from_mm(200, 10)
    zero = DesignFactors(structure_load_factor=1, tare_fraction=1)
    assert utilization(6, 2.5, BASE_LIFT, 20_000, section, factors=zero).floor == 0
    # Report rating sweep, M = Fi L / 16 and W = (b^4 - bi^4) / (6b).
    moment = (2.5 - 0.25) * 20_000 * 9.80665 * 6 / 16
    modulus = (0.2**4 - 0.18**4) / 1.2
    result = utilization(6, 2.5, BASE_LIFT, 20_000, section)
    assert result.floor == pytest.approx(moment / (modulus * 301_750_000))
    assert result.governing == result.floor > 1


def test_bigger_section_reduces_utilization():
    small = utilization(6.0, 2.5, BASE_LIFT, 25_000, SHS.from_mm(200, 10)).governing
    big = utilization(6.0, 2.5, BASE_LIFT, 25_000, SHS.from_mm(250, 12)).governing
    assert big < small


# --- citations -------------------------------------------------------------

def test_factor_citation_resolves_with_fixture(tmp_path):
    """With a valid wiki fixture, the citation resolves to the DNV factor value."""
    page = (tmp_path / "wikis" / "marine-engineering" / "wiki" / "standards"
            / "dnvgl-st-e271.md")
    page.parent.mkdir(parents=True)
    page.write_text(
        '---\ncode_id: dnvgl-st-e271\npublisher: DNV\nrevision: "2017"\n---\n# DNV 2.7-1\n')
    from digitalmodel.citations.registry import get_offshore_container_factor
    cv = get_offshore_container_factor("primary_structure_load", repo_root=tmp_path)
    assert cv.value == 2.5
    assert cv.citation.code_id == "dnvgl-st-e271"


def test_factor_citations_degrade_gracefully(tmp_path):
    """No resolvable wiki page -> empty dict + RuntimeWarning, never raises."""
    import digitalmodel.structural.offshore_container.dnv_2_7_1 as mod
    mod._CITATION_WARNED = False
    empty = tmp_path / "empty_clone"
    (empty / "wikis").mkdir(parents=True)  # valid clone, but no E271 page
    with pytest.warns(RuntimeWarning):
        out = factor_citations(repo_root=empty)
    assert out == {}


# --- hand-calculated values (#3325) ----------------------------------------
# Synthetic case: L = 6.0 m, B = 2.5 m, so the plan half-diagonal is
# 0.5 * sqrt(36 + 6.25) = 3.25 m; a link height of 3.25 m gives v = 45 deg.
# R = 10 000 kg, SHS 200 x 10, Re = 355 MPa, four pad eyes, pad-eye area
# 0.002 m^2. Factors are the module's stated design basis (2.5, 3, 5, 0.85,
# tare 0.25), written out here as numbers rather than read from the code.
G0 = 9.80665
HAND = dict(length=6.0, width=2.5, lift_height=3.25, rating_kg=10_000.0,
            section=SHS(b=0.2, t=0.01), fy=355e6, n_padeyes=4,
            padeye_area_m2=0.002)
AREA = 0.2 ** 2 - 0.18 ** 2                  # 7.6e-3 m^2
MODULUS = (0.2 ** 4 - 0.18 ** 4) / 12 / 0.1  # 4.585333e-4 m^3
ALLOW = 0.85 * 355e6                         # 301.75 MPa


def test_hand_case_sling_angle_is_45_deg():
    assert utilization(**HAND).sling_angle_to_vertical_deg == pytest.approx(45.0, rel=1e-12)


def test_hand_case_pad_eye_top_rail_and_floor():
    u = utilization(**HAND)
    fp_per = 3 * 10_000 * G0 / 3          # Fp shared by n - 1 = 3 pad eyes: R g
    rsl = fp_per * math.sqrt(2)           # / cos 45 deg
    assert u.rsl_kN == pytest.approx(rsl / 1e3, rel=1e-12)
    assert u.rsl_kN == pytest.approx(138.687, abs=5e-4)
    # inward component fp_per * tan 45 deg = fp_per, axial in the top rail
    assert u.top_rail == pytest.approx(fp_per / AREA / ALLOW, rel=1e-12)
    assert u.pad_eye == pytest.approx(rsl / 0.002 / ALLOW, rel=1e-12)
    # Fi = (2.5 R - 0.25 R) g as a UDL on one long rail carrying half of it
    w = (2.25 * 10_000 * G0 / 2) / 6.0
    moment = w * 6.0 ** 2 / 8
    assert u.floor == pytest.approx(moment / MODULUS / ALLOW, rel=1e-12)
    assert (round(u.top_rail, 4), round(u.pad_eye, 4), round(u.floor, 4)) == (
        0.0428, 0.2298, 0.5980)
    assert u.governing == u.floor
    assert u.FL_kN == pytest.approx(2.5 * 10_000 * G0 / 1e3, rel=1e-12)


def test_single_pad_eye_uses_five_R_g_vertical():
    """#3325: n_padeyes=1 was clamped to 2 and took 3 R g instead of 5 R g."""
    u = utilization(**{**HAND, "n_padeyes": 1})
    assert u.rsl_kN == pytest.approx(5 * 10_000 * G0 / 1e3, rel=1e-12)
    assert u.sling_angle_to_vertical_deg == 0.0
    assert u.top_rail == 0.0
    assert u.pad_eye == pytest.approx(5 * 10_000 * G0 / 0.002 / ALLOW, rel=1e-12)
    # the floor check does not depend on the pad-eye arrangement
    assert u.floor == pytest.approx(utilization(**HAND).floor, rel=1e-12)


def test_two_pad_eyes_share_on_one():
    u = utilization(**{**HAND, "n_padeyes": 2})
    assert u.rsl_kN == pytest.approx(3 * 10_000 * G0 * math.sqrt(2) / 1e3, rel=1e-12)


def test_more_than_four_pad_eyes_share_as_four():
    five = utilization(**{**HAND, "n_padeyes": 5})
    four = utilization(**HAND)
    assert five.rsl_kN == pytest.approx(four.rsl_kN, rel=1e-12)


def test_tare_cannot_exceed_rating_even_with_positive_floor_load():
    # At the default load factor of 2.5, T/R just above 1 still gives Fi > 0.
    with pytest.raises(ValueError, match="tare_fraction"):
        DesignFactors(tare_fraction=math.nextafter(1.0, math.inf))
    case = utilization(**{**HAND, "rating_kg": 18000})
    moment = 2.25 * 18000 * G0 * 6 / 16
    assert case.floor == pytest.approx(moment / MODULUS / ALLOW)
    assert case.floor > 1


@pytest.mark.parametrize("field,value", [("rating_kg", None), ("n_padeyes", "4"), ("length", True)])
def test_required_scalar(field, value):
    with pytest.raises(ValueError, match=field):
        utilization(**{**HAND, field: value})

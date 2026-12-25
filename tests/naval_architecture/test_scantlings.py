# ABOUTME: Golden tests for class-rule scantling checks — minimum plate
# ABOUTME: thickness, plate thickness for pressure, stiffener section modulus.
import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.scantlings import (
    check_minimum_plate_thickness,
    check_plate_thickness_pressure,
    check_stiffener_section_modulus,
    material_factor_f1,
    minimum_plate_thickness,
    plate_aspect_factor,
    plate_thickness_for_pressure,
    required_section_modulus,
)


# --- aspect factor ka = (1.1 - 0.25 s/l)^2, capped at 1.0 --------------------
def test_plate_aspect_factor():
    assert math.isclose(plate_aspect_factor(1.0, 1.0), 0.7225, rel_tol=1e-9)
    assert math.isclose(plate_aspect_factor(2.0, 2.5), 0.81, rel_tol=1e-9)
    assert plate_aspect_factor(0.8, 2.5) == 1.0  # (1.02)^2 -> capped


# --- plate thickness for lateral pressure -----------------------------------
def test_plate_thickness_for_pressure():
    # s=0.8, l=2.5 (ka=1.0), p=100 kN/m^2, sigma=160 -> 9.992 mm.
    t = plate_thickness_for_pressure(0.8, 2.5, 100.0, 160.0)
    assert math.isclose(t, 15.8 * 0.8 * 10.0 / math.sqrt(160.0), rel_tol=1e-9)
    assert math.isclose(t, 9.9926, rel_tol=1e-4)


def test_plate_thickness_adds_corrosion():
    base = plate_thickness_for_pressure(0.8, 2.5, 100.0, 160.0)
    with_corr = plate_thickness_for_pressure(0.8, 2.5, 100.0, 160.0,
                                             corrosion_mm=1.5)
    assert math.isclose(with_corr - base, 1.5, rel_tol=1e-9)


# --- required stiffener section modulus -------------------------------------
def test_required_section_modulus():
    # s=0.8, l=2.5, p=100, sigma=160, m=12 -> 260.42 cm^3.
    z = required_section_modulus(0.8, 2.5, 100.0, 160.0)
    assert math.isclose(z, 1000 * 100 * 0.8 * 2.5 ** 2 / (12 * 160), rel_tol=1e-9)
    assert math.isclose(z, 260.4167, rel_tol=1e-4)


def test_section_modulus_simply_supported_is_larger():
    clamped = required_section_modulus(0.8, 2.5, 100.0, 160.0, m_factor=12.0)
    ss = required_section_modulus(0.8, 2.5, 100.0, 160.0, m_factor=8.0)
    assert ss > clamped
    assert math.isclose(ss / clamped, 12.0 / 8.0, rel_tol=1e-9)


# --- minimum plate thickness by location ------------------------------------
def test_minimum_plate_thickness():
    # L=150, bottom C304 (5.0 + 0.04L), mild steel -> 11.0 mm.
    assert math.isclose(minimum_plate_thickness(150.0, "bottom"), 11.0,
                        rel_tol=1e-9)
    # Higher-strength steel reduces the length term only, by 1/sqrt(f1).
    ah36 = minimum_plate_thickness(150.0, "bottom", yield_mpa=355.0)
    assert math.isclose(ah36, 5.0 + 6.0 / math.sqrt(1.39), rel_tol=1e-9)
    assert round(ah36, 3) == 10.089
    assert ah36 < 11.0
    with pytest.raises(KeyError):
        minimum_plate_thickness(150.0, "funnel")


def test_material_factor_f1():
    assert material_factor_f1(235.0) == 1.0
    assert math.isclose(material_factor_f1(355.0), 1.39, rel_tol=1e-9)


# --- compliance-style pass/fail checks --------------------------------------
def test_check_dicts_shape_and_pass():
    chk = check_plate_thickness_pressure(12.0, 0.8, 2.5, 100.0, 160.0)
    assert set(chk) == {"name", "code", "pass", "value", "required", "unit"}
    assert chk["code"] == "DNV Rules for Ships Pt.3 Ch.1 (January 2011)"
    assert chk["pass"] is True            # 12 >= 9.99
    assert chk["unit"] == "mm"

    fail = check_plate_thickness_pressure(8.0, 0.8, 2.5, 100.0, 160.0)
    assert fail["pass"] is False          # 8 < 9.99


def test_check_section_modulus_and_min_thickness():
    z = check_stiffener_section_modulus(300.0, 0.8, 2.5, 100.0, 160.0)
    assert z["pass"] is True              # 300 >= 260.4
    assert z["unit"] == "cm³"

    t = check_minimum_plate_thickness(10.0, 150.0, "bottom")
    assert t["pass"] is False             # 10 < 11.0
    assert t["required"] == 11.0
    # A 14.0 mm bottom plate at L 150, mild steel, meets C304 (11.0 mm).
    assert check_minimum_plate_thickness(14.0, 150.0, "bottom")["pass"] is True


# --- #6181: DNV Rules for Ships, Jan 2011, Pt.3 Ch.1 --------------------------
# Sec.2 B203 tabulated f1; Sec.6 C202 keel t = 7.0 + 0.05 L1/sqrt(f1) + t_k,
# C304 bottom 5.0 + 0.04 L1/sqrt(f1) + t_k, C402 inner bottom
# t0 + 0.03 L1/sqrt(f1) + t_k, L1 = L but not above 300 m.
@pytest.mark.parametrize("reh, f1", [(235.0, 1.00), (265.0, 1.08), (315.0, 1.28),
                                     (335.0, 1.35), (355.0, 1.39), (390.0, 1.47)])
def test_material_factor_f1_is_the_rule_table(reh, f1):
    assert material_factor_f1(reh) == pytest.approx(f1, abs=1e-12)
    assert material_factor_f1(np.int32(reh)) == pytest.approx(f1, abs=1e-12)


def test_material_factor_f1_between_and_beyond_the_table():
    # B201/B203 give one f1 per strength group ("yield point not less than"):
    # between grades f1 is that of the highest tabulated yield not above ReH
    # (A34 at 335 is 1.35); no credit beyond NV-40 (390).
    for reh, f1 in ((264.999, 1.00), (300.0, 1.08), (314.0, 1.08),
                    (325.0, 1.28), (334.9, 1.28), (345.0, 1.35),
                    (354.9, 1.35), (389.9, 1.39), (390.001, 1.47)):
        assert material_factor_f1(reh) == pytest.approx(f1, abs=1e-12), reh
    assert material_factor_f1(460.0) == pytest.approx(1.47, abs=1e-12)
    assert material_factor_f1(200.0) == pytest.approx(200.0 / 235.0, abs=1e-12)
    for bad in (math.nan, math.inf, 0.0, -235.0):
        with pytest.raises(ValueError, match="yield_mpa"):
            material_factor_f1(bad)


def test_bottom_minimum_thickness_worked_example():
    # L 200 m, ReH 355, t_k 0: C304 5.0 + 0.04 x 200 / sqrt(1.39) = 11.786 mm.
    t = minimum_plate_thickness(200.0, "bottom", yield_mpa=355.0)
    assert t == pytest.approx(5.0 + 8.0 / math.sqrt(1.39), abs=1e-9)
    assert round(t, 3) == 11.786
    assert minimum_plate_thickness(np.int32(200), "bottom", np.int32(355)) == t
    assert minimum_plate_thickness(200.0, "bottom", 355.0, corrosion_mm=1.5) \
        == pytest.approx(t + 1.5, abs=1e-12)


def test_keel_minimum_thickness_is_c202_and_not_below_bottom():
    # C202: 7.0 + 0.05 x 200 / sqrt(1.39) = 15.482 mm; never below bottom.
    keel = minimum_plate_thickness(np.int32(200), "keel", np.int32(355))
    assert round(keel, 3) == 15.482
    for length in (100.0, 150.0, 300.0, 400.0):
        for reh in (235.0, 335.0, 390.0):
            assert minimum_plate_thickness(length, "keel", reh) > \
                minimum_plate_thickness(length, "bottom", reh)


def test_minimum_thickness_caps_length_at_300_m():
    at_cap = minimum_plate_thickness(300.0, "bottom")
    assert at_cap == pytest.approx(5.0 + 0.04 * 300.0, abs=1e-12)  # 17.0
    assert minimum_plate_thickness(350.0, "bottom") == at_cap
    with pytest.raises(ValueError, match="length_m"):
        minimum_plate_thickness(math.nan, "bottom")
    with pytest.raises(ValueError, match="corrosion_mm"):
        minimum_plate_thickness(200.0, "bottom", corrosion_mm=math.nan)


def test_inner_bottom_is_c402_with_t0():
    # C402: t0 + 0.03 L1/sqrt(f1); default t0 7.0 (hold below hatch, no ceiling).
    # L 100: 7.0 + 3.0 = 10.0; L 150: 7.0 + 4.5 = 11.5; L 200, ReH 355:
    # 7.0 + 6.0/sqrt(1.39) = 12.089.
    assert minimum_plate_thickness(100.0, "inner_bottom") == pytest.approx(10.0)
    assert minimum_plate_thickness(150.0, "inner_bottom") == pytest.approx(11.5)
    assert round(minimum_plate_thickness(200.0, "inner_bottom", 355.0), 3) == 12.089
    assert check_minimum_plate_thickness(9.0, 100.0, "inner_bottom")["pass"] is False
    assert check_minimum_plate_thickness(11.0, 150.0, "inner_bottom")["pass"] is False
    # Other C402 cases: 6.0 (hold, no ceiling) and 5.0 (ceiling, tanks, voids).
    assert minimum_plate_thickness(150.0, "inner_bottom", t0_mm=6.0) == pytest.approx(10.5)
    assert minimum_plate_thickness(150.0, "inner_bottom", t0_mm=np.int32(5)) \
        == pytest.approx(9.5)
    assert check_minimum_plate_thickness(
        9.5, 150.0, "inner_bottom", t0_mm=5.0)["pass"] is True
    for bad in (4.0, 6.5, math.nan):
        with pytest.raises(ValueError, match="t0_mm"):
            minimum_plate_thickness(150.0, "inner_bottom", t0_mm=bad)
    with pytest.raises(ValueError, match="inner_bottom"):
        minimum_plate_thickness(150.0, "bottom", t0_mm=5.0)
    with pytest.raises(TypeError, match="t0_mm"):
        minimum_plate_thickness(150.0, "inner_bottom", t0_mm=True)


def test_rule_edition_label():
    chk = check_minimum_plate_thickness(12.0, 150.0, "inner_bottom")
    assert "2011" in chk["code"] and "Pt.3 Ch.1" in chk["code"]


@pytest.mark.parametrize("bad", [True, np.bool_(True), 200 + 0j,
                                 np.complex128(200), np.timedelta64(200),
                                 np.datetime64("2026-01-01")])
def test_wrong_typed_numbers_are_refused(bad):
    with pytest.raises(TypeError, match="length_m"):
        minimum_plate_thickness(bad, "bottom")
    with pytest.raises(TypeError, match="corrosion_mm"):
        minimum_plate_thickness(150.0, "bottom", corrosion_mm=bad)
    with pytest.raises(TypeError, match="yield_mpa"):
        material_factor_f1(bad)


@pytest.mark.parametrize("bad", [None, "200", np.array([200.0, 300.0])])
def test_non_numbers_are_refused(bad):
    with pytest.raises(TypeError):
        minimum_plate_thickness(bad, "bottom")


def test_nan_and_missing_values_are_refused():
    import pandas as pd
    with pytest.raises(ValueError, match="length_m"):
        minimum_plate_thickness(np.float32("nan"), "bottom")
    with pytest.raises((TypeError, ValueError)):
        minimum_plate_thickness(pd.Series([np.nan, np.nan]), "bottom")
    with pytest.raises(TypeError):
        minimum_plate_thickness(pd.NA, "bottom")
    with pytest.raises(ValueError, match="actual_t_mm"):
        check_minimum_plate_thickness(math.nan, 150.0, "bottom")


# --- second read, round 3: f1 between grades ---------------------------------
@pytest.mark.parametrize("reh, expected", [
    # Bottom, L 200: 5.0 + 8.0/sqrt(f1) with the grade the steel meets.
    (300.0, 12.698),   # NV-27, f1 1.08: 8/1.039230 = 7.698
    (314.0, 12.698),   # NV-27, f1 1.08
    (345.0, 11.885),   # A34, f1 1.35: 8/1.161895 = 6.885
])
def test_bottom_minimum_between_grades_uses_grade_met(reh, expected):
    assert round(minimum_plate_thickness(200.0, "bottom", reh), 3) == expected


def test_thin_plate_between_grades_fails():
    # 12.082 mm passed with interpolated f1 1.276; the NV-27 rule needs 12.698.
    chk = check_minimum_plate_thickness(12.082, 200.0, "bottom", 314.0)
    assert chk["pass"] is False
    assert chk["required"] == 12.7


# --- second read, round 3: strings, bytes and arrays -------------------------
@pytest.mark.parametrize("bad", ["5", b" 5 ", np.str_("5"), np.bytes_(b"5"),
                                 np.array(np.timedelta64(5)),
                                 np.array([np.timedelta64(5)]),
                                 np.array(True), np.array(["5"])])
def test_t0_mm_wrong_types_are_refused(bad):
    with pytest.raises(TypeError, match="t0_mm"):
        check_minimum_plate_thickness(9.5, 150.0, "inner_bottom", t0_mm=bad)


@pytest.mark.parametrize("bad", ["200", b"200", np.str_("200"),
                                 np.array([True]), np.array(True),
                                 np.array([np.timedelta64(200)]),
                                 np.array(np.datetime64("2026-01-01")),
                                 np.array([200 + 0j]), np.array([[200.0, 1.0]])])
def test_length_wrong_typed_arrays_and_text_are_refused(bad):
    with pytest.raises(TypeError, match="length_m"):
        minimum_plate_thickness(bad, "bottom")
    with pytest.raises(TypeError, match="length_m"):
        check_minimum_plate_thickness(8.0, bad, "keel")


@pytest.mark.parametrize("wrap", [np.array, lambda v: np.array([v]),
                                  lambda v: np.array([[v]], dtype=np.int32)])
def test_one_element_real_arrays_are_read_as_their_value(wrap):
    t = minimum_plate_thickness(wrap(200), "bottom", wrap(355))
    assert t == minimum_plate_thickness(200.0, "bottom", 355.0)
    assert isinstance(t, float)
    chk = check_minimum_plate_thickness(wrap(20), wrap(150), "bottom")
    assert chk["pass"] is True
    assert chk["value"] == 20.0 and isinstance(chk["value"], float)
    assert minimum_plate_thickness(150.0, "inner_bottom", t0_mm=wrap(5)) \
        == pytest.approx(9.5)


def test_one_element_nan_array_and_masked_are_refused():
    with pytest.raises(ValueError, match="length_m"):
        minimum_plate_thickness(np.array([np.nan]), "bottom")
    with pytest.raises(ValueError, match="length_m"):
        minimum_plate_thickness(np.ma.masked, "bottom")
    with pytest.raises(ValueError, match="length_m"):
        minimum_plate_thickness(np.ma.array([200.0], mask=[True]), "bottom")


def test_empty_array_is_refused():
    with pytest.raises(TypeError, match="length_m"):
        minimum_plate_thickness(np.array([]), "bottom")

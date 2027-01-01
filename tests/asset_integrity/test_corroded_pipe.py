# ABOUTME: Tests for corroded-pipe remaining strength (B31G / Modified B31G /
# ABOUTME: RSTRENG) — golden hand-calcs, regimes, monotonicity, validation.
"""Tests for digitalmodel.asset_integrity.corroded_pipe."""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.corroded_pipe import (
    SMYS_PSI,
    CorrodedPipeResult,
    allowable_flaw_length,
    b31g_original,
    b31g_original_allowable_length,
    folias_modified,
    folias_original,
    modified_b31g,
    rstreng_effective_area,
    safety_factor_for_location_class,
)

# Reference defect: 30 in OD x 0.375 in WT, d=0.15 in (40% WT), L=8 in, X52.
D, T, DEPTH, LEN, SMYS = 30.0, 0.375, 0.15, 8.0, 52_000.0


# --- Folias factors --------------------------------------------------------
def test_folias_original_parabolic():
    # z = 8^2 / (30*0.375) = 5.6889 -> sqrt(1+0.8z) = 2.356
    assert folias_original(5.68889) == pytest.approx(2.3561, rel=1e-3)


def test_folias_original_infinite_regime_returns_none():
    assert folias_original(25.0) is None


def test_original_decimal_geometry_at_regime_change():
    # 6² / (12 * .150) = 20. M = sqrt(17), area ratio = 1/3, intact = 1430 psi.
    result = b31g_original(12, .150, .075, 6, 52000, maop_psi=600)
    assert result.failure_pressure_psi == pytest.approx(2860 / (3 - 1 / math.sqrt(17)))
    assert result.acceptable is True
    longer = b31g_original(12, .150, .075, math.nextafter(6, math.inf), 52000, maop_psi=600)
    assert longer.failure_pressure_psi == pytest.approx(715)
    assert longer.acceptable is False


def test_allowable_length_includes_pressure_equality():
    # Long flaw pressure = 2 * 66000 * (.312 - .034) / 30 / 1.39 = 880 psi.
    args = (30, .312, .034, 60000)
    assert allowable_flaw_length(*args, 880, method="original") == 1000
    assert allowable_flaw_length(*args, 881, method="original") == pytest.approx(
        math.sqrt(20 * 30 * .312)
    )


@pytest.mark.parametrize("depth", [np.complex128(complex(.1, np.nan)), np.complex64(.1 + 1j)])
def test_pipe_depth_requires_a_real_measurement(depth):
    with pytest.raises(ValueError, match="depth"):
        modified_b31g(20, .5, depth, 5, 52000, maop_psi=1000)
    with pytest.raises(ValueError, match="depths_in"):
        rstreng_effective_area(20, .5, [0, 5], [depth, .1], 52000, maop_psi=1000)


def test_folias_modified_two_part():
    assert folias_modified(5.68889) == pytest.approx(2.1120, rel=1e-3)
    # z > 50 uses the linear branch
    assert folias_modified(60.0) == pytest.approx(0.032 * 60 + 3.3, rel=1e-6)


# --- Golden hand calculations ----------------------------------------------
def test_modified_b31g_golden():
    r = modified_b31g(D, T, DEPTH, LEN, SMYS)
    assert isinstance(r, CorrodedPipeResult)
    assert r.flow_stress_psi == pytest.approx(62_000.0)
    assert r.intact_pressure_psi == pytest.approx(1550.0, rel=1e-4)
    assert r.area_ratio == pytest.approx(0.34, rel=1e-6)
    assert r.failure_pressure_psi == pytest.approx(1219.3, rel=2e-3)
    assert r.rsf == pytest.approx(0.7866, rel=2e-3)


def test_original_b31g_golden():
    r = b31g_original(D, T, DEPTH, LEN, SMYS)
    assert r.flow_stress_psi == pytest.approx(57_200.0)
    assert r.intact_pressure_psi == pytest.approx(1430.0, rel=1e-4)
    assert r.failure_pressure_psi == pytest.approx(1182.6, rel=2e-3)
    assert r.details["regime"] == "parabolic"


def test_original_more_conservative_than_modified():
    orig = b31g_original(D, T, DEPTH, LEN, SMYS).failure_pressure_psi
    mod = modified_b31g(D, T, DEPTH, LEN, SMYS).failure_pressure_psi
    assert orig < mod


# --- Regimes & limits ------------------------------------------------------
def test_original_infinite_length_regime():
    r = b31g_original(D, T, DEPTH, 40.0, SMYS)   # z ~ 142 > 20
    assert r.details["regime"] == "infinite_length"
    assert math.isinf(r.folias_factor)
    # P_f = 2*flow*t/D*(1 - d/t) = 1430 * 0.6
    assert r.failure_pressure_psi == pytest.approx(1430.0 * 0.6, rel=1e-3)


def test_zero_defect_recovers_intact_pressure():
    r = modified_b31g(D, T, 0.0, LEN, SMYS)
    assert r.area_ratio == pytest.approx(0.0)
    assert r.failure_pressure_psi == pytest.approx(r.intact_pressure_psi, rel=1e-6)
    assert r.rsf == pytest.approx(1.0, rel=1e-6)


def test_deeper_defect_lowers_failure_pressure():
    shallow = modified_b31g(D, T, 0.075, LEN, SMYS).failure_pressure_psi
    deep = modified_b31g(D, T, 0.30, LEN, SMYS).failure_pressure_psi
    assert deep < shallow


def test_longer_defect_lowers_failure_pressure():
    short = modified_b31g(D, T, DEPTH, 3.0, SMYS).failure_pressure_psi
    long = modified_b31g(D, T, DEPTH, 16.0, SMYS).failure_pressure_psi
    assert long < short


# --- RSTRENG effective area ------------------------------------------------
@pytest.mark.parametrize("field", ["positions_in", "depths_in"])
@pytest.mark.parametrize("index, dtype, imaginary", [
    (0, np.complex128, np.nan),
    (1, np.complex64, 1.0),
    (2, np.complex128, 0.0),
])
def test_rstreng_rejects_complex_profile_measurements(field, index, dtype, imaginary):
    # The real parts alone form a valid profile. Test RSTRENG independently of B31G.
    profile = {"positions_in": [0, 2.5, 5], "depths_in": [0.1, 0.1, 0.1]}
    readings = profile[field]
    readings[index] = dtype(complex(readings[index], imaginary))
    with pytest.raises(ValueError, match=field):
        rstreng_effective_area(20, 0.5, **profile, smys_psi=52000, maop_psi=1000)


@pytest.mark.parametrize("field", ["positions_in", "depths_in"])
@pytest.mark.parametrize("dtype", ["datetime64[ns]", "timedelta64[ns]"])
def test_rstreng_rejects_time_vectors_before_conversion(field, dtype):
    # Casting nanosecond arrays to object would turn these times into valid inches.
    profile = {"positions_in": [0, 5], "depths_in": [0, 0]}
    profile[field] = np.array(profile[field], dtype=dtype)
    with pytest.raises(ValueError, match=field):
        rstreng_effective_area(20, 0.5, **profile, smys_psi=52000, maop_psi=1000)


def test_rstreng_rectangular_more_conservative_than_modified():
    # Uniform-depth profile -> effective A/A0 = d/t (0.40) > 0.85*d/t (0.34),
    # so RSTRENG predicts a lower failure pressure than Modified B31G.
    r = rstreng_effective_area(D, T, [0.0, LEN], [DEPTH, DEPTH], SMYS)
    mod = modified_b31g(D, T, DEPTH, LEN, SMYS)
    assert r.area_ratio == pytest.approx(0.40, rel=1e-6)
    assert r.failure_pressure_psi < mod.failure_pressure_psi


def test_rstreng_reports_critical_segment():
    # A deep notch in the middle of an otherwise shallow profile.
    xs = [0.0, 2.0, 4.0, 6.0, 8.0]
    ds = [0.02, 0.05, 0.25, 0.05, 0.02]
    r = rstreng_effective_area(D, T, xs, ds, SMYS)
    assert r.method == "RSTRENG"
    assert r.failure_pressure_psi > 0
    assert "critical_length_in" in r.details


def test_rstreng_validates_inputs():
    with pytest.raises(ValueError):
        rstreng_effective_area(D, T, [0.0, 1.0], [0.1], SMYS)        # mismatched
    with pytest.raises(ValueError):
        rstreng_effective_area(D, T, [1.0, 0.0], [0.1, 0.1], SMYS)   # not increasing
    with pytest.raises(ValueError):
        rstreng_effective_area(D, T, [0.0, 1.0], [0.1, 0.5], SMYS)   # depth > t


# --- acceptance vs MAOP ----------------------------------------------------
def test_acceptable_flag_vs_maop():
    r_lo = modified_b31g(D, T, DEPTH, LEN, SMYS, maop_psi=500.0)
    r_hi = modified_b31g(D, T, DEPTH, LEN, SMYS, maop_psi=1200.0)
    assert r_lo.acceptable is True       # safe ~877 psi >= 500
    assert r_hi.acceptable is False      # safe ~877 psi <  1200


# --- allowable flaw length (regenerated B31G table) ------------------------
def test_allowable_length_decreases_with_depth():
    shallow = allowable_flaw_length(D, T, 0.075, SMYS, 800.0)
    deep = allowable_flaw_length(D, T, 0.20, SMYS, 800.0)
    assert deep < shallow


def test_allowable_length_meets_design_pressure():
    L = allowable_flaw_length(D, T, DEPTH, SMYS, 900.0)
    safe = modified_b31g(D, T, DEPTH, L, SMYS).safe_pressure_psi
    assert safe == pytest.approx(900.0, rel=5e-3)


# --- material table & validation ------------------------------------------
def test_smys_table_grades():
    assert SMYS_PSI["X52"] == 52_000.0
    assert SMYS_PSI["X65"] == 65_000.0


def test_geometry_validation():
    with pytest.raises(ValueError):
        modified_b31g(0.0, T, DEPTH, LEN, SMYS)
    with pytest.raises(ValueError):
        modified_b31g(D, T, T + 0.1, LEN, SMYS)   # depth exceeds wall


# --- Original B31G allowable length vs the published ASME table -------------
# Golden values from ASME B31G-2012 page-26 allowable-defect-length table,
# OD = 20 in (d in., t in. -> allowable longitudinal length in.).
ASME_OD = 20.0


@pytest.mark.parametrize("d, t, expected_L", [
    (0.10, 0.500, 9.48),   # B-parameter regime
    (0.15, 0.500, 4.72),
    (0.25, 0.625, 3.76),
    (0.10, 0.219, 1.93),
    (0.05, 0.500, 14.17),  # shallow -> B capped at 4.0
    (0.04, 0.344, 11.75),  # shallow -> B capped at 4.0
    (0.50, 0.625, 1.78),   # d/t = 0.80 boundary (still acceptable)
])
def test_b31g_allowable_length_matches_asme_table(d, t, expected_L):
    L = b31g_original_allowable_length(ASME_OD, t, d)
    assert L == pytest.approx(expected_L, abs=0.02)


def test_b31g_allowable_length_rejects_above_80pct():
    # d/t = 0.18/0.219 = 0.822 > 0.80 -> not acceptable (table shows 0).
    assert b31g_original_allowable_length(ASME_OD, 0.219, 0.18) == 0.0


def test_b31g_allowable_length_decreases_with_depth():
    shallow = b31g_original_allowable_length(ASME_OD, 0.5, 0.10)
    deep = b31g_original_allowable_length(ASME_OD, 0.5, 0.30)
    assert deep < shallow


@pytest.mark.parametrize("fn", [folias_original, folias_modified])
@pytest.mark.parametrize("z", [True, None, "4", math.nan, math.inf, -1])
def test_folias_requires_a_squared_length_ratio(fn, z):
    with pytest.raises(ValueError, match="z"):
        fn(z)


@pytest.mark.parametrize("value", [True, np.bool_(True), []])
def test_location_class_cannot_be_a_flag_or_list(value):
    with pytest.raises(ValueError, match="location_class"):
        safety_factor_for_location_class(value)


@pytest.mark.parametrize("fn", [b31g_original, modified_b31g])
def test_pressure_requires_positive_bore(fn):
    with pytest.raises(ValueError, match="geometry"):
        fn(2, 1, 0.2, 10, SMYS, maop_psi=1000)


@pytest.mark.parametrize("fn, expected", [(b31g_original, 858), (modified_b31g, 1127.184)])
def test_small_integer_length_does_not_wrap(fn, expected):
    # 16**2 / 11.25 = 22.75556. Original gives 1430 * 0.6.
    # Modified gives 1550 * 0.66 / (1 - 0.34/M) with M = 3.6785...
    r = fn(D, T, DEPTH, np.uint8(16), SMYS, maop_psi=900)
    assert r.failure_pressure_psi == pytest.approx(expected, abs=0.001)
    assert r.acceptable is False


@pytest.mark.parametrize("x, depths", [
    ([0, 8], [False, DEPTH]),
    ([0, 8], ["0", "0.15"]),
    ([False, 8], [DEPTH, DEPTH]),
    ([0, 8], np.ma.array([0, DEPTH], mask=[True, False])),
    ([[0, 8]], [[DEPTH, DEPTH]]),
])
def test_rstreng_requires_two_measured_vectors(x, depths):
    with pytest.raises(ValueError, match="positions_in|depths_in"):
        rstreng_effective_area(D, T, x, depths, SMYS, maop_psi=900)


@pytest.mark.parametrize("method", ["", None, "rstreng", "model"])
def test_length_inversion_requires_a_known_method(method):
    with pytest.raises(ValueError, match="method"):
        allowable_flaw_length(D, T, DEPTH, SMYS, 900, method=method)


@pytest.mark.parametrize("method", ["original", "modified"])
def test_no_length_when_intact_pipe_fails(method):
    # Even the higher intact pressure gives only 1550 / 1.39 = 1115.11 psi.
    assert allowable_flaw_length(D, T, DEPTH, SMYS, 1200, method=method) == 0


def test_chart_uses_full_diameter_wall_product():
    # d/t = 1/3, B = sqrt((20/13)^2 - 1), D*t = 270 square inches.
    assert b31g_original_allowable_length(np.uint8(90), np.uint8(3), 1) == pytest.approx(
        1.12 * math.sqrt((20 / 13)**2 - 1) * math.sqrt(270)
    )


def test_chart_includes_exact_decimal_depth_limit():
    # 0.276 / 0.345 = 0.8 exactly. B = sqrt((80/73)^2 - 1).
    expected = 1.12 * math.sqrt((80 / 73)**2 - 1) * math.sqrt(20 * 0.345)
    assert b31g_original_allowable_length(20, 0.345, 0.276) == pytest.approx(expected)
    assert b31g_original_allowable_length(20, 0.345, 0.276001) == 0


def test_rstreng_uses_full_diameter_wall_product():
    # Uniform depth gives A/A0 = 1/3, z = 400/270 and M = 1.386...
    r = rstreng_effective_area(np.uint8(90), np.uint8(3), [0, 20], [1, 1],
                               SMYS, maop_psi=2500)
    assert r.failure_pressure_psi == pytest.approx(3627.753, abs=0.001)
    assert r.acceptable is True

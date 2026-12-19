"""Tests for digitalmodel.wind (issue #4974, phase 1).

No public worked example could be retrieved for this change (the source
documents were not reachable), so every check is a hand calculation written
out below. All coefficients in this file are ILLUSTRATIVE INPUTS chosen for
easy arithmetic; none is a code value.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.wind import (
    CylinderStructure,
    DesignWind,
    FroyaTypeModel,
    GustCurveModel,
    LogLawProfile,
    MissingCodeValue,
    PowerLawProfile,
    WindBasis,
    compare_bases,
    compare_conversions,
    dynamic_pressure,
    load_register,
    log_decrement_from_damping_ratio,
    parse_register,
    period_seconds,
    vortex_check,
    wind_force,
)

# Illustrative Froya-type coefficients: C = 0.1 (c1 = 0), I_U = 0.2 (i1 = i2 = 0), a = 0.5.
ILLUSTRATIVE_FROYA = dict(z_ref=10.0, t_ref=3600.0, a=0.5, c0=0.1, c1=0.0, c2=1.0,
                          i0=0.2, i1=0.0, i2=0.0)
# Illustrative gust curve U_t / U_3600.
ILLUSTRATIVE_CURVE = [(3.0, 1.5), (60.0, 1.25), (3600.0, 1.0)]


def froya(**overrides) -> FroyaTypeModel:
    return FroyaTypeModel(name="froya-illustrative", **{**ILLUSTRATIVE_FROYA, **overrides})


# ---------------------------------------------------------------- averaging


def test_period_labels():
    assert [period_seconds(p) for p in ("3 s", "10 s", "30 s", "1 min", "10 min", "1 h")] == [
        3.0, 10.0, 30.0, 60.0, 600.0, 3600.0]
    with pytest.raises(ValueError):
        period_seconds("2 h")


def test_froya_type_conversion_hand_calc():
    # At z = z_ref = 10 m: U = U0 * (1 - a * I * ln(t/3600)) = U0 * (1 - 0.1 ln(t/3600)).
    # 1 h -> 3 s with U0 = 30 m/s: ln(3/3600) = -7.0900768; factor 1.70900768; U = 51.2702 m/s.
    model = froya()
    assert model.convert(30.0, "1 h", "3 s", 10.0) == pytest.approx(30.0 * (1 + 0.1 * math.log(3600 / 3)))
    assert model.convert(30.0, "1 h", "3 s", 10.0) == pytest.approx(51.27023, rel=1e-6)
    # Inverse: 3 s -> 1 h returns the reference speed.
    assert model.convert(51.27023, "3 s", "1 h", 10.0) == pytest.approx(30.0, rel=1e-6)
    # Height term at z = 40 m, t = 1 h: U = 30 * (1 + 0.1 ln 4) = 30 * 1.1386294 = 34.15888 m/s.
    assert model.speed(30.0, "1 h", 40.0) == pytest.approx(34.15888, rel=1e-6)


def test_froya_type_speed_dependence_round_trip():
    # With c1, i1 non-zero the gust ratio depends on U0; inversion must still round-trip.
    model = froya(c1=0.15, c2=0.5, i1=0.04, i2=0.2)
    ratio_low = model.convert(10.0, "1 h", "3 s", 10.0) / 10.0
    ratio_high = model.convert(40.0, "1 h", "3 s", 10.0) / 40.0
    assert ratio_high > ratio_low  # I_U grows with U0 when i1 > 0
    u3 = model.convert(25.0, "10 min", "3 s", 50.0)
    assert model.convert(u3, "3 s", "10 min", 50.0) == pytest.approx(25.0, rel=1e-9)


def test_froya_from_mapping_requires_all_coefficients():
    with pytest.raises(ValueError, match="missing"):
        FroyaTypeModel.from_mapping("x", {"z_ref": 10.0})


def test_gust_curve_hand_calc():
    # ratio(600 s): w = ln(600/60)/ln(3600/60) = 2.302585/4.094345 = 0.5623830
    # ratio = 1.25 + w * (1.0 - 1.25) = 1.1094043
    curve = GustCurveModel("durst-illustrative", ILLUSTRATIVE_CURVE)
    assert curve.ratio("10 min") == pytest.approx(1.1094043, rel=1e-6)
    # 30 m/s hourly -> 10 min: 30 * 1.1094043 = 33.28213 m/s
    assert curve.convert(30.0, "1 h", "10 min") == pytest.approx(33.28213, rel=1e-6)
    # 10 min -> 3 s: 33.28213 * 1.5 / 1.1094043 = 45.0 m/s (= 30 * 1.5)
    assert curve.convert(33.28213, "10 min", "3 s") == pytest.approx(45.0, rel=1e-6)
    with pytest.raises(ValueError, match="outside the tabulated range"):
        curve.ratio(1.0)


def test_compare_conversions_spread():
    # From 30 m/s hourly at 10 m to 3 s: Froya-type 51.27023, gust curve 45.0.
    table = compare_conversions(30.0, "1 h", 10.0, [froya(), GustCurveModel("curve", ILLUSTRATIVE_CURVE)],
                                targets=["3 s", "1 h"])
    spread = table.spread()["3 s"]
    assert spread.maximum == pytest.approx(51.27023, rel=1e-6)
    assert spread.minimum == pytest.approx(45.0)
    assert spread.ratio == pytest.approx(51.27023 / 45.0, rel=1e-6)
    assert spread.max_row == "froya-illustrative" and spread.min_row == "curve"
    assert table.spread()["1 h"].ratio == pytest.approx(1.0)
    assert "max/min" in table.to_markdown()


# ---------------------------------------------------------------- profiles


def test_power_and_log_profiles_hand_calc():
    # Power law alpha = 0.1: 30 * 4**0.1 = 30 * 1.1486984 = 34.46095 m/s.
    assert PowerLawProfile("p", 0.1).speed(30.0, 10.0, 40.0) == pytest.approx(34.46095, rel=1e-6)
    # Log law z0 = 0.01 m: 30 * ln(4000)/ln(1000) = 30 * 8.2940496/6.9077553 = 36.02063 m/s.
    assert LogLawProfile("l", 0.01).speed(30.0, 10.0, 40.0) == pytest.approx(36.02063, rel=1e-6)


def _register(values: dict):
    return parse_register({
        "documents": {"doc": {"title": "Test document", "edition": "test"}},
        "values": values,
    })


def test_profile_from_confirmed_register_table():
    reg = _register({"profile.alpha": {
        "document": "doc", "locator": "Table 1", "locator_status": "confirmed",
        "value": {"open sea": 0.1, "town": 0.3}}})
    prof = PowerLawProfile.from_value("p", reg["profile.alpha"], item="open sea")
    assert prof.alpha == 0.1 and prof.source.locator == "Table 1"
    with pytest.raises(ValueError, match="is a table"):
        PowerLawProfile.from_value("p", reg["profile.alpha"])


# ---------------------------------------------------------------- loads


def test_pressure_and_force_hand_calc():
    # q = 0.5 * 1.2 * 30**2 = 540 Pa; F = 1.0 * 540 * 2.0 = 1080 N; with factor 1.1: 1188 N.
    assert dynamic_pressure(1.2, 30.0) == pytest.approx(540.0)
    assert wind_force(1.2, 30.0, 1.0, 2.0).force == pytest.approx(1080.0)
    assert wind_force(1.2, 30.0, 1.0, 2.0, {"k": 1.1}).force == pytest.approx(1188.0)


# ---------------------------------------------------------------- vortex shedding


def test_vortex_check_hand_calc():
    # D = 2 m, f_n = 0.5 Hz, St = 0.2, U = 5 m/s:
    #   f_s = 0.2 * 5 / 2 = 0.5 Hz; U_cr = 0.5 * 2 / 0.2 = 5.0 m/s; Vr = 5 / (0.5 * 2) = 5.0
    # zeta = 0.01: delta = 2*pi*0.01/sqrt(0.9999) = 0.06283500
    # m_e = 500 kg/m, rho = 1.2: Sc = 2 * 500 * 0.062835 / (1.2 * 4) = 13.09063
    common = dict(speed=5.0, diameter=2.0, natural_frequency=0.5, mass_per_length=500.0,
                  rho=1.2, strouhal=0.2, lock_in_band=(4.0, 8.0), damping_ratio=0.01)
    assert log_decrement_from_damping_ratio(0.01) == pytest.approx(0.06283500, rel=1e-6)
    check = vortex_check(**common)
    assert check.shedding_frequency == pytest.approx(0.5)
    assert check.critical_speed == pytest.approx(5.0)
    assert check.reduced_velocity == pytest.approx(5.0)
    assert check.scruton == pytest.approx(13.09063, rel=1e-6)
    assert check.in_band and check.lock_in
    assert not vortex_check(**common, scruton_limit=10.0).lock_in  # Sc 13.09 >= 10
    assert vortex_check(**common, scruton_limit=20.0).lock_in  # Sc 13.09 < 20
    assert not vortex_check(**{**common, "speed": 9.0}).in_band  # Vr = 9 outside [4, 8]
    with pytest.raises(ValueError, match="exactly one"):
        vortex_check(**common, log_decrement=0.05)


# ---------------------------------------------------------------- register


def test_package_register_has_no_untranscribed_numbers():
    reg = load_register()
    assert len(list(reg.keys())) > 0
    # Every entry names a document and a locator; none holds a number that was
    # not confirmed against its document.
    for key in reg.keys():
        entry = reg[key]
        assert entry.source.document and entry.source.locator
        if entry.value is not None:
            assert entry.source.locator_status == "confirmed", key


def test_missing_value_raises_with_locator():
    reg = load_register()
    missing = reg.missing()
    assert missing
    with pytest.raises(MissingCodeValue, match="ISO 19901-1"):
        reg["froya.iso.coefficients"].require()


def test_value_with_unconfirmed_locator_is_rejected():
    with pytest.raises(ValueError, match="confirm the locator"):
        _register({"x": {"document": "doc", "locator": "somewhere", "value": 0.2}})
    with pytest.raises(ValueError, match="not listed"):
        _register({"x": {"document": "other", "locator": "Table 1"}})


# ---------------------------------------------------------------- comparison runner


def test_compare_bases_hand_calc():
    stack = CylinderStructure(name="stack", diameter=2.0, height=40.0, projected_area=2.0,
                              natural_frequency=0.5, mass_per_length=500.0, damping_ratio=0.01)
    design = DesignWind(speed=30.0, period="1 h", height=10.0)
    offshore = WindBasis(name="offshore-froya", period="3 s", conversion=froya(),
                         rho=1.2, force_coefficient=1.0, strouhal=0.2, lock_in_band=(4.0, 8.0))
    onshore = WindBasis(name="onshore-curve", period="1 h",
                        conversion=GustCurveModel("curve", ILLUSTRATIVE_CURVE),
                        profile=PowerLawProfile("p", 0.1), rho=1.2, force_coefficient=1.0,
                        strouhal=0.2, lock_in_band=(4.0, 8.0))
    table = compare_bases([offshore, onshore], design, stack)
    off, on = table.rows
    # Offshore: Froya-type own height term at 40 m, 3 s:
    #   U = 30 * (1 + 0.1 ln 4) * (1 + 0.1 ln 1200) = 30 * 1.1386294 * 1.7090077 = 30 * 1.9459263 = 58.37779 m/s
    assert off["U_z_m_s"] == pytest.approx(30 * (1 + 0.1 * math.log(4)) * (1 + 0.1 * math.log(1200)))
    assert off["U_z_m_s"] == pytest.approx(58.37779, rel=1e-6)
    # Onshore: hourly kept, power law to 40 m = 34.46095 m/s; q = 0.5 * 1.2 * 34.46095**2 = 0.6 * 1187.5571 = 712.5343 Pa
    assert on["U_z_m_s"] == pytest.approx(34.46095, rel=1e-6)
    assert on["q_Pa"] == pytest.approx(712.5343, rel=1e-6)
    assert on["F_N"] == pytest.approx(2 * 712.5343, rel=1e-6)
    # Vr onshore = 34.46095 / 1.0 = 34.46 -> outside [4, 8]; no lock-in at the design speed.
    assert on["lock_in"] is False
    assert on["U_cr_m_s"] == pytest.approx(5.0)
    spread = table.spread()["F_N"]
    assert spread.max_row == "offshore-froya" and spread.min_row == "onshore-curve"
    # Force scales with U^2: ratio = (58.37779 / 34.46095)**2 = 2.869729
    assert spread.ratio == pytest.approx((58.37779 / 34.46095) ** 2, rel=1e-6)
    md = table.to_markdown()
    assert "offshore-froya" in md and "max/min" in md


def test_compare_bases_rejects_missing_profile_for_curve():
    stack = CylinderStructure(name="s", diameter=1.0, height=20.0, projected_area=1.0,
                              natural_frequency=1.0, mass_per_length=100.0, log_decrement=0.05)
    basis = WindBasis(name="b", period="1 h", conversion=GustCurveModel("c", ILLUSTRATIVE_CURVE),
                      rho=1.2, force_coefficient=1.0)
    with pytest.raises(ValueError, match="height profile"):
        compare_bases([basis], DesignWind(30.0, "1 h", 10.0), stack)


def test_basis_using_untranscribed_register_value_stops():
    reg = load_register()
    stack = CylinderStructure(name="s", diameter=1.0, height=10.0, projected_area=1.0,
                              natural_frequency=1.0, mass_per_length=100.0, log_decrement=0.05)
    basis = WindBasis(name="dnv", period="1 h", conversion=GustCurveModel("c", ILLUSTRATIVE_CURVE),
                      rho=reg["froya.iso.coefficients"], force_coefficient=1.0)
    with pytest.raises(MissingCodeValue):
        compare_bases([basis], DesignWind(30.0, "1 h", 10.0), stack)

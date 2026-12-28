"""Current loads on unit members (#5003), checked against hand calculations.

Reference case: D = 1 m, Cd = 0.65, rho = 1025 kg/m3, V_s = 1.0 m/s, d = 100 m.
K = 0.5 rho Cd D = 0.5 * 1025 * 0.65 * 1 = 333.125 N/m per (m/s)^2.

Slab:      F = K Vs^2 d           = 333.125 * 100        = 33 312.5 N
           M = F d/2              = 33 312.5 * 50         = 1 665 625 N m
1/7 power: integral ((h/d)^(2/7)) dh over 0..d = 7d/9 = 77.777.. m
           F = 333.125 * 700/9                            = 25 909.722 N
           integral h (h/d)^(2/7) dh = 7 d^2/16 = 4375 m^2
           M = 333.125 * 4375                             = 1 457 421.875 N m
DNV wind:  V = Vs (1 - s/d0), d0 = 50 m, zero below.
           integral (1 - s/d0)^2 ds = d0/3 = 16.667 m;  F = 5 552.083 N
           integral (d - s)(1 - s/d0)^2 ds = d d0/3 - d0^2/12 = 1458.333 m^2
           M = 333.125 * 1458.333                         = 485 807.29 N m
"""

from __future__ import annotations

import csv
import math
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.current_loads import (
    PROFILE_RULES,
    PowerLawProfile,
    SumProfile,
    TabulatedProfile,
    dnv_cd_steady,
    drag_per_metre,
    linear_shear_profile,
    load_register,
    member_load,
    reference_spread,
    reynolds_number,
    slab_profile,
    spread_by_step,
    spread_summary,
    spread_table_markdown,
)
from digitalmodel.current_loads import lookup
from digitalmodel.current_loads.codes import PostCriticalReynoldsWarning, dnv_cd_reynolds_check
from digitalmodel.current_loads.sources import MissingCodeValue, parse_register

K = 0.5 * 1025.0 * 0.65 * 1.0
D_W = 100.0
REL = 1e-9
REPO = Path(__file__).resolve().parents[2]


def test_drag_per_metre_hand():
    assert drag_per_metre(1.0, 1.0, 0.65) == pytest.approx(333.125)
    # 2 m/s, D = 0.5 m, Cd = 1.05: 0.5*1025*1.05*0.5*4 = 1076.25 N/m
    assert drag_per_metre(2.0, 0.5, 1.05) == pytest.approx(1076.25)


def test_slab_reference():
    ld = member_load(slab_profile(1.0, D_W), 1.0, 0.65)
    assert ld.force == pytest.approx(33312.5, rel=REL)
    assert ld.moment_seabed == pytest.approx(1665625.0, rel=REL)
    assert ld.centre_depth == pytest.approx(50.0)


def test_power_law_1_7_reference():
    p = PowerLawProfile(1.0, D_W)
    assert p.speed(0.0) == 1.0 and p.speed(D_W) == 0.0
    assert p.speed(50.0) == pytest.approx(0.5 ** (1 / 7))
    ld = member_load(p, 1.0, 0.65)
    assert ld.force == pytest.approx(K * 7 * D_W / 9, rel=REL)
    assert ld.force == pytest.approx(25909.7222, rel=1e-8)
    assert ld.moment_seabed == pytest.approx(K * 7 * D_W**2 / 16, rel=REL)
    assert ld.lever_above_seabed == pytest.approx(9 * D_W / 16, rel=REL)  # 56.25 m


def test_power_law_partial_depth_hand():
    # surface to 50 m, alpha = 1/7: integral over h = 50..100 of (h/100)^(2/7) dh
    # = (7/9) * 100 * (1 - 0.5^(9/7)) = 45.8855... m
    p = PowerLawProfile(1.0, D_W)
    expected = (7 / 9) * 100 * (1 - 0.5 ** (9 / 7))
    ld = member_load(p, 1.0, 1.0, 0.0, 50.0)
    assert ld.force == pytest.approx(512.5 * expected, rel=REL)


def test_power_law_matches_numeric_sum_profile():
    p = PowerLawProfile(1.3, 80.0, exponent=0.2)
    exact = member_load(p, 1.0, 1.0, 10.0, 70.0)
    num = member_load(SumProfile((p,)), 1.0, 1.0, 10.0, 70.0)
    assert num.force == pytest.approx(exact.force, rel=1e-7)
    assert num.moment_seabed == pytest.approx(exact.moment_seabed, rel=1e-7)


def test_dnv_wind_generated_reference():
    p = PROFILE_RULES["dnv_wind_linear_d0"](1.0, D_W)
    assert p.speed(25.0) == pytest.approx(0.5)
    assert p.speed(60.0) == 0.0
    ld = member_load(p, 1.0, 0.65)
    assert ld.force == pytest.approx(K * 50 / 3, rel=REL)
    assert ld.moment_seabed == pytest.approx(K * (100 * 50 / 3 - 50**2 / 12), rel=REL)
    assert ld.moment_seabed == pytest.approx(485807.29, rel=1e-8)


def test_linear_shear_full_depth_triangle():
    # V from 1 at surface to 0 at seabed: integral (1-s/d)^2 ds = d/3
    # moment about seabed: integral h (h/d)^2 dh = d^2/4
    ld = member_load(linear_shear_profile(1.0, D_W), 1.0, 0.65)
    assert ld.force == pytest.approx(K * D_W / 3, rel=REL)
    assert ld.moment_seabed == pytest.approx(K * D_W**2 / 4, rel=REL)


def test_linear_shear_with_bottom_speed():
    # V = 1 - 0.5 s/d: integral V^2 ds = d (1 - 0.5 + 0.25/3) = 58.333 m (d = 100)
    ld = member_load(linear_shear_profile(1.0, D_W, bottom_speed=0.5), 1.0, 1.0)
    assert ld.force == pytest.approx(512.5 * 100 * (1 - 0.5 + 0.25 / 3), rel=REL)


def test_tabulated_measured_profile_hand():
    # measured: 1.2 m/s at 0 m, 0.8 m/s at 20 m, 0.4 m/s at 60 m, 0.2 m/s at 100 m
    # segment integral of V^2 over length L, linear a->b: L (a^2 + ab + b^2)/3
    p = TabulatedProfile((0, 20, 60, 100), (1.2, 0.8, 0.4, 0.2), 100.0)
    seg = [(20, 1.2, 0.8), (40, 0.8, 0.4), (40, 0.4, 0.2)]
    i0 = sum(L * (a * a + a * b + b * b) / 3 for L, a, b in seg)  # 20.267+14.933+3.733 = 38.933
    assert i0 == pytest.approx(38.9333333, rel=1e-8)
    ld = member_load(p, 1.0, 1.0)
    assert ld.force == pytest.approx(512.5 * i0, rel=REL)
    assert p.speed(40.0) == pytest.approx(0.6)


def test_tabulated_rejects_partial_cover_and_negative():
    with pytest.raises(ValueError):
        TabulatedProfile((5, 100), (1.0, 0.5), 100.0)
    with pytest.raises(ValueError):
        TabulatedProfile((0, 100), (1.0, -0.1), 100.0)
    with pytest.raises(ValueError):
        member_load(slab_profile(1.0, 100.0), 1.0, 0.65, 0.0, 120.0)


def test_sum_profile_tidal_plus_wind():
    # tidal 1/7 (0.6 m/s) + wind linear to 50 m (0.4 m/s): at surface V = 1.0
    d = 100.0
    tidal = PowerLawProfile(0.6, d)
    wind = PROFILE_RULES["dnv_wind_linear_d0"](0.4, d)
    s = SumProfile((tidal, wind))
    assert s.speed(0.0) == pytest.approx(1.0)
    assert s.speed(75.0) == pytest.approx(tidal.speed(75.0))
    # below 50 m only the tidal part acts: force 50..100 equals the tidal-only force
    assert member_load(s, 1.0, 1.0, 50.0, 100.0).force == pytest.approx(
        member_load(tidal, 1.0, 1.0, 50.0, 100.0).force, rel=1e-7)


def test_dnv_cd_steady():
    assert dnv_cd_steady(0.0) == 0.65
    assert dnv_cd_steady(5e-2) == 1.05
    assert dnv_cd_steady(1e-3) == pytest.approx((29 - 12) / 20)  # 0.85
    # continuous at both ends of the transition
    assert dnv_cd_steady(1e-4 * (1 + 1e-9)) == pytest.approx(0.65, abs=1e-8)
    assert dnv_cd_steady(1e-2 * (1 - 1e-9)) == pytest.approx(1.05, abs=1e-8)


def test_reynolds_reference_case():
    assert reynolds_number(1.0, 1.0) == pytest.approx(1.0 / 1.19e-6)


def test_reference_spread_and_steps():
    with pytest.warns(PostCriticalReynoldsWarning):
        rows = reference_spread()
    summary = spread_summary(rows)
    assert summary["force_min"] == pytest.approx(25909.72, rel=1e-6)
    assert summary["force_max"] == pytest.approx(53812.5, rel=1e-9)  # slab, Cd 1.05
    assert summary["force_ratio"] == pytest.approx((9 / 7) * (1.05 / 0.65), rel=1e-9)
    steps = spread_by_step(rows)
    assert steps["profile"]["force"] == pytest.approx(9 / 7, rel=1e-9)
    assert steps["profile"]["moment"] == pytest.approx(8 / 7, rel=1e-9)
    assert steps["cd"]["force"] == pytest.approx(1.05 / 0.65)


def test_missing_2sk_coefficient_is_not_borrowed():
    with pytest.warns(PostCriticalReynoldsWarning, match="tidal.*wind"):
        rows = reference_spread(surface_speed=2.0)
    missing = next(r for r in rows if r.basis.code == "API RP 2SK")
    assert missing.basis.cd is None and missing.load is None and missing.f_surface is None
    assert "not established" in spread_table_markdown([missing])
    assert spread_summary(rows) == spread_summary([r for r in rows if r is not missing])
    with pytest.raises(ValueError, match="no total-current loads"):
        spread_summary([missing])
    # Explicit input remains a what-if calculation: 0.5 * 1025 * 2² * 0.8 * 100.
    with pytest.warns(PostCriticalReynoldsWarning, match="tidal.*wind"):
        supplied = reference_spread(cd_2sk=0.8, surface_speed=2.0)
    example = next(r for r in supplied if r.basis.code == "API RP 2SK")
    assert example.basis.cd_basis == "input"
    assert example.load.force == pytest.approx(164000)


def test_one_metre_verification_by_code():
    # x = height above bed / 100 m. The member spans x = 0.75 to 0.76.
    # Divide the integral of x^(2 alpha) by its width 0.01.
    # For linear shear the mean square is (a² + ab + b²) / 3.
    factors = {
        "slab": 1.0,
        "power_1_5": 500 / 7 * (0.76 ** (7 / 5) - 0.75 ** (7 / 5)),
        "power_1_7": 700 / 9 * (0.76 ** (9 / 7) - 0.75 ** (9 / 7)),
        "linear_shear": (0.76**2 + 0.76 * 0.75 + 0.75**2) / 3,
    }
    path = REPO / "docs/domains/current/current-1m-verification.csv"
    with path.open(newline="", encoding="utf-8") as fh:
        rows = list(csv.DictReader(fh))
    assert rows == lookup.verification_rows()
    assert {(r["water_depth_m"], r["surface_speed_m_per_s"], r["top_m"], r["bottom_m"])
            for r in rows} == {("100", "2", "24", "25")}
    indexed = {(r["profile"], r["code"], r["surface"]): r for r in rows}
    assert len(indexed) == len(rows) == len(factors) * 7
    for profile, factor in factors.items():
        for code, prefix in (("DNV-RP-C205", "dnv.cd.steady_"),
                             ("API RP 2A-WSD", "api2a.cd."),
                             ("ISO 19902", "iso19902.cd.")):
            for surface, cd in (("smooth", 0.65), ("rough", 1.05)):
                row = indexed[profile, code, surface]
                assert row["cd_basis"] == prefix + surface
                assert row["cd_status"] == ("confirmed" if code == "DNV-RP-C205" else "to verify")
                assert float(row["cd"]) == cd
                assert float(row["profile_factor"]) == pytest.approx(factor, abs=5e-9)
                assert float(row["K"]) == pytest.approx(cd * factor, abs=5e-9)
                # Slab with Cd = 1: 0.5 * 1025 * 2² * 1 * 1 = 2050 N.
                assert float(row["force_N"]) == pytest.approx(2050 * cd * factor, abs=0.0005)
                assert float(row["code_max_min"]) == 1.0
        missing = indexed[profile, "API RP 2SK", "not established"]
        for key in ("cd", "cd_status", "K", "force_N", "code_max_min"):
            assert missing[key] == "not established"


def test_code_spread_compares_only_like_surfaces(monkeypatch):
    # Synthetic sensitivity check. Double one smooth input, leaving rough unchanged.
    bases = lookup.reference_bases()
    varied = [replace(b, cd=2 * b.cd) if b.cd_basis == "api2a.cd.smooth" else b for b in bases]
    monkeypatch.setattr(lookup, "reference_bases", lambda: varied)
    ratios = {"smooth": 2.0, "rough": 1.0}
    for row in lookup.verification_rows():
        if row["surface"] in ratios:
            assert float(row["code_max_min"]) == ratios[row["surface"]]


def test_register_entries_cite_clause_and_status():
    reg = load_register()
    assert reg and all(v.clause and v.clause_status in ("confirmed", "to verify") for v in reg.values())
    with pytest.raises(MissingCodeValue):
        reg["api2sk.cd.circular_member"].require()
    bad = {"documents": {"x": {"title": "X", "edition": "1"}},
           "values": {"k": {"value": 1, "unit": "-", "document": "x", "clause": "c", "clause_status": "maybe"}}}
    with pytest.raises(ValueError):
        parse_register(bad)


def test_committed_lookup_csv_matches_generator():
    path = REPO / "docs/domains/current/current-unit-member-lookup.csv"
    with open(path, newline="", encoding="utf-8") as fh:
        committed = list(csv.DictReader(fh))
    assert committed == lookup.build_rows()


def test_lookup_rows_hand_values():
    rows = {(r["profile"], r["water_depth_m"], r["depth_m"], r["surface_speed_m_per_s"]): r
            for r in lookup.build_rows()}
    # slab, d = 100, surface to 50 m, 1 m/s, Cd = 1: F = 512.5*50 = 25.625 kN, lever 75 m
    r = rows[("slab", "100", "50", "1")]
    assert float(r["force_0_to_depth_kN"]) == pytest.approx(25.625)
    assert float(r["moment_seabed_kNm"]) == pytest.approx(1921.875)
    # power law, d = 100, 2 m/s: total = 0.5*1025*4*700/9 = 159 444.4 N
    r = rows[("power_1_7", "100", "100", "2")]
    assert float(r["total_force_kN"]) == pytest.approx(159.4444, abs=1e-4)
    assert math.isclose(float(r["f_at_depth_N_per_m"]), 0.0)


# --------------------------------------------------------------- issue #5198
# Entries confirmed from the repository's wind register, which records a read of
# the public October 2010 copy of DNV-RP-C205: Sec. 6.7.1.5, p. 56.

WIND_REGISTER = REPO / "src/digitalmodel/wind/data/wind_basis_register.yml"
CONFIRMED_5198 = (
    "dnv.cd.steady_smooth",
    "dnv.cd.steady_rough",
    "dnv.cd.steady_transition",
    "dnv.cd.steady_reynolds_min",
)


def _wind_cds():
    import yaml

    with open(WIND_REGISTER, encoding="utf-8") as fh:
        entry = yaml.safe_load(fh)["values"]["cylinder.dnv.cds"]
    assert entry["locator_status"] == "confirmed"
    assert entry["locator"].startswith("6.7.1.5, p. 56")
    return entry


def test_confirmed_entries_cite_6_7_1_5_and_their_source():
    reg = load_register()
    for key in CONFIRMED_5198:
        assert reg[key].clause_status == "confirmed", key
        assert reg[key].clause.startswith("Sec. 6.7.1.5, p. 56"), key
    # Sec. 6.7.2 (the register's former citation) is no longer cited for C_DS.
    assert not any("6.7.2" in reg[k].clause for k in CONFIRMED_5198)


def test_6_7_1_5_smooth_and_rough_limits_match_the_read_record():
    """Sec. 6.7.1.5: C_DS = 0.65 below k/D 1e-4 and 1.05 above 1e-2."""
    cds = _wind_cds()["value"]
    reg = load_register()
    assert reg["dnv.cd.steady_smooth"].value == cds["smooth"] == 0.65
    assert reg["dnv.cd.steady_rough"].value == cds["rough"] == 1.05
    assert dnv_cd_steady(1e-5) == cds["smooth"]
    assert dnv_cd_steady(2e-2) == cds["rough"]


def test_6_7_1_5_transition_matches_the_read_record():
    """Sec. 6.7.1.5: C_DS = (29 + 4 log10(k/D)) / 20 for 1e-4 < k/D < 1e-2."""
    cds = _wind_cds()["value"]
    for ratio in (2e-4, 1e-3, 5e-3):
        expected = (cds["a"] + cds["b"] * math.log10(ratio)) / cds["div"]
        assert dnv_cd_steady(ratio) == pytest.approx(expected, rel=1e-12)
    # hand value: k/D = 1e-3 -> (29 - 12) / 20 = 0.85
    assert dnv_cd_steady(1e-3) == pytest.approx(0.85, rel=1e-12)


def test_6_7_1_5_reynolds_limit_and_reference_case_warning():
    """Sec. 6.7.1.5 applies for Re > 1e6; the reference case is at about 8.4e5."""
    assert "Re > 1e6" in _wind_cds()["locator"]
    check = dnv_cd_reynolds_check(1.0, 1.0)
    assert check["reynolds_min"] == 1.0e6
    assert check["reynolds"] == pytest.approx(1.0 / 1.19e-6)  # 840 336
    assert check["below_range"] is True
    with pytest.warns(PostCriticalReynoldsWarning, match="8.4e\\+05"):
        reference_spread()
    # At 2 m/s the surface is in range, but both profiles decay to zero.
    assert dnv_cd_reynolds_check(1.0, 2.0)["below_range"] is False
    with pytest.warns(PostCriticalReynoldsWarning, match="tidal.*wind"):
        reference_spread(surface_speed=2.0)


def test_reynolds_range_below_surface():
    # At 1.25 m/s the 50 m linear wind profile reaches 1.19 m/s at 2.4 m.
    with pytest.warns(PostCriticalReynoldsWarning, match="tidal.*wind") as caught:
        rows = reference_spread(surface_speed=1.25)
    wind = next(r for r in rows if r.basis.component_only and r.basis.surface == "smooth")
    assert wind.load.force == pytest.approx(333.125 * 1.25**2 * 50 / 3)
    # Tidal threshold = 100 (1 - (1.19 / 1.25)^7) = 29.1306 m.
    assert "tidal from 29.1306 m, wind from 2.4 m" in str(caught[0].message)
    # In 2 m of water the wind profile stays in range, tidal still reaches zero.
    with pytest.warns(PostCriticalReynoldsWarning, match="tidal") as shallow:
        reference_spread(surface_speed=1.25, water_depth=2.0)
    assert all("wind" not in str(w.message) for w in shallow)


@pytest.mark.parametrize("name", ["diameter", "water_depth", "surface_speed", "cd_2sk"])
def test_reference_spread_requires_real_scalars(name):
    import numpy as np

    for value in (True, np.bool_(True), np.ma.masked, np.nan, "1 m",
                  np.timedelta64(1, "D"), np.datetime64("2026-01-01"), np.complex128(1j)):
        with pytest.raises((TypeError, ValueError), match=name):
            reference_spread(**{name: value})
    if name != "cd_2sk":
        with pytest.raises(TypeError, match=name):
            reference_spread(**{name: None})


def test_roughness_table_reference_and_status():
    """Table 6-1 steel values match the read record; marine growth stays unconfirmed."""
    import yaml

    with open(WIND_REGISTER, encoding="utf-8") as fh:
        wind = yaml.safe_load(fh)["values"]["cylinder.dnv.roughness_m"]
    assert wind["locator"] == "Table 6-1, p. 56"
    k = load_register()["dnv.roughness.k"]
    assert k.clause.startswith("Table 6-1, p. 56")
    assert k.value["steel_new_uncoated"] == wind["value"]["new_uncoated"]
    assert k.value["steel_painted"] == wind["value"]["painted"]
    assert k.value["steel_highly_corroded"] == wind["value"]["highly_corroded"]
    assert k.clause_status == "to verify"


def test_entries_still_to_verify_count():
    """Issue #5198: 18 entries were 'to verify'; three of them were confirmed.

    Issue #5705: five more were confirmed against the public October 2010 copy of
    DNV-RP-C205 (tidal exponent, wind-current reference depth and factor,
    superposition, sea water viscosity); sea water density became a module value.
    """
    statuses = [v.clause_status for v in load_register().values()]
    assert statuses.count("to verify") == 10


def test_iso19901_profile_locator_is_clause_9_currents():
    """Issue #6068: ISO 19901-1:2015 has Currents in Clause 9; Clause 8 is Waves.

    Read from the public contents preview of STN EN ISO 19901-1:2016 (the
    second edition, which supersedes the 2005 edition). The locator changes,
    the entry stays 'to verify'.
    """
    entry = load_register()["iso19901.profile.rule"]
    assert isinstance(entry.clause, str)
    assert entry.clause.startswith("ISO 19901-1:2015 (2nd ed.) Clause 9 Currents")
    assert "9.3 current profile" in entry.clause
    assert "9.4 current profile stretching" in entry.clause
    assert "Clause 8 Currents" not in entry.clause
    assert "Clause 8 is Waves" in entry.clause
    assert entry.clause_status == "to verify"


def test_api2sk_profile_locator_is_3_5_current():
    """Issue #6068: API RP 2SK 3rd ed. has current criteria in 3.5 Current.

    Read from API's May 2008 Addendum contents: Section 3 is Environmental
    Criteria (3.5 Current); Section 4 is Environmental Forces and Vessel Motions.
    """
    entry = load_register()["api2sk.profile.rule"]
    assert isinstance(entry.clause, str)
    assert entry.clause.startswith("Sec. 3.5 Current, under Sec. 3 Environmental Criteria")
    assert "Sec. 4 environmental criteria" not in entry.clause
    assert "Sec. 4 is Environmental Forces and Vessel Motions" in entry.clause
    assert entry.clause_status == "to verify"


@pytest.mark.parametrize("speed", [float("nan"), float("inf"), -float("inf"), -0.1])
def test_drag_per_metre_refuses_non_finite_or_negative_speed(speed):
    """Issue #6366: a NaN or infinite speed raises, as reynolds_number does."""
    with pytest.raises(ValueError, match="speed must be finite and >= 0"):
        drag_per_metre(speed, 1.0, 1.0)


@pytest.mark.parametrize("speed", [float("nan"), float("inf")])
def test_drag_per_metre_refuses_numpy_non_finite_speed(speed):
    import numpy as np

    for typed in (np.float64(speed), np.float32(speed)):
        with pytest.raises(ValueError, match="speed must be finite and >= 0"):
            drag_per_metre(typed, 1.0, 1.0)


@pytest.mark.parametrize(
    "speed, diameter, cd, rho",
    [(1e200, 1e200, 1.0, 1025.0), (1e155, 1.0, 1.0, 1025.0), (1.0, 1e200, 1e200, 1025.0)],
)
def test_drag_per_metre_refuses_overflowed_result(speed, diameter, cd, rho):
    """Issue #6366: finite inputs whose product overflows to inf raise."""
    with pytest.raises(ValueError, match="not finite"):
        drag_per_metre(speed, diameter, cd, rho)


def test_drag_per_metre_float32_speed_computes_in_float64():
    """A float32 speed of 1e20 squares past the float32 range (3.4e38); the
    result is 0.5 * 1025 * 1 * 1 * 1e40 = 5.125e42 N/m, finite in float64."""
    import numpy as np

    result = drag_per_metre(np.float32(1e20), 1.0, 1.0)
    assert type(result) is float
    assert result == pytest.approx(0.5 * 1025.0 * float(np.float32(1e20)) ** 2, rel=1e-12)


def test_drag_per_metre_accepts_numpy_integer_and_zero_speed():
    """D = 0.5 m, Cd = 1.05, V = 2 m/s: 0.5 * 1025 * 1.05 * 0.5 * 4 = 1076.25 N/m."""
    import numpy as np

    assert drag_per_metre(np.int32(2), 0.5, 1.05) == pytest.approx(1076.25, rel=1e-12)
    assert drag_per_metre(np.int64(2), np.int32(1), 1.05) == pytest.approx(2152.5, rel=1e-12)
    assert drag_per_metre(0.0, 1.0, 1.0) == 0.0
    assert drag_per_metre(np.int32(0), 1.0, 1.0) == 0.0


@pytest.mark.parametrize("speed", [None, "1.0", "fast"])
def test_drag_per_metre_refuses_non_numeric_speed(speed):
    with pytest.raises(TypeError):
        drag_per_metre(speed, 1.0, 1.0)


def test_audit_unknown_case_key():
    with pytest.raises(ValueError, match="speed"):
        reference_spread(speed=2)
    assert reference_spread(surface_speed=2)[4].load.force == pytest.approx(133250)


def test_audit_shallow_member_moment():
    import numpy as np

    # 512.5 times integral of (1-s)(1-s/2000)^(2/7) from 0 to 1.
    load = member_load(PowerLawProfile(1, np.float32(2000)), 1, 1, 0, 1)
    assert load.moment_bottom == pytest.approx(256.237797)
    assert type(load.water_depth) is float


def test_audit_step_ratios_match_cd():
    from digitalmodel.current_loads.codes import evaluate, reference_bases

    bases = reference_bases()
    bases[6] = replace(bases[6], cd=0.80)
    rows = [evaluate(bases[i], 1, 2, 100) for i in (4, 5, 0, 6)]
    for order in (rows, rows[::-1]):
        assert spread_by_step(order)["profile"] == pytest.approx(
            {"force": 9 / 7, "moment": 8 / 7})
    with pytest.raises(ValueError):
        spread_by_step([rows[0], rows[1], rows[3]])
    with pytest.raises(ValueError):
        spread_by_step(rows + [evaluate(bases[0], 1, 3, 100)])


@pytest.mark.parametrize("depths", [(0, 50, None), (0, None, 100)])
def test_audit_missing_tabulated_depth(depths):
    with pytest.raises(ValueError, match="depth"):
        TabulatedProfile(depths, (1, 2, 1), 100)


def test_audit_member_arithmetic_keeps_float_precision():
    import numpy as np

    for rho in (np.float16(1025), "1025"):
        load = member_load(slab_profile(1, 100), 1, 1, s_bottom=np.float16(100), rho=rho)
        assert load.force == pytest.approx(51250)
        assert load.moment_bottom == load.moment_seabed == pytest.approx(2562500)
    check = dnv_cd_reynolds_check(1, np.float16(2))
    assert check["reynolds"] == pytest.approx(2 / 1.19e-6)
    assert check["below_range"] is False


def test_audit_shear_endpoint():
    profile = linear_shear_profile(0.81, 20)
    assert profile.speed(20) == 0
    assert member_load(profile, 1, 1).force == pytest.approx(512.5 * 0.81**2 * 20 / 3)


@pytest.mark.parametrize("empty", [True, False])
def test_audit_undefined_step_ratios(empty):
    rows = [] if empty else reference_spread(surface_speed=0)
    with pytest.raises(ValueError, match="spread"):
        spread_by_step(rows)


@pytest.mark.parametrize("depths", [
    np.ma.array([0.0, 50.0, 100.0], mask=True),
    np.ma.array([0.0, 50.0, 100.0], mask=[False, True, False]),
    [0.0, True, 100.0], [0.0, np.timedelta64(50, "s"), 100.0], [0.0, 50 + 0j, 100.0],
    [0.0, "50", 100.0], [0.0, np.nan, 100.0],
])
def test_audit_r2_tabulated_depths_refuse_masked_and_non_real(depths):
    with pytest.raises(ValueError, match="depths"):
        TabulatedProfile(depths, (1.0, 2.0, 1.0), 100.0)


def test_audit_r2_tabulated_masked_speed_and_bool_depth():
    with pytest.raises(ValueError, match="speeds"):
        TabulatedProfile((0.0, 50.0, 100.0), np.ma.array([1.0, 2.0, 1.0], mask=[0, 1, 0]), 100.0)
    with pytest.raises(ValueError, match="water_depth"):
        TabulatedProfile((0.0, 1.0), (1.0, 1.0), True)


def test_audit_r2_tabulated_unmasked_and_int32_accepted():
    profile = TabulatedProfile(np.ma.array(np.array([0, 50, 100], dtype=np.int32)),
                               np.array([1, 2, 1], dtype=np.int32), np.int32(100))
    assert profile.depths == (0.0, 50.0, 100.0) and profile.speed(25) == 1.5

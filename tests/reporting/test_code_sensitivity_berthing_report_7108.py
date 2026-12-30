# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision F of the code_sensitivity report: berthing worked by hand (#7108).

A synthetic 50,000 t (40,000 DWT) bulk carrier, LBP 190 m, beam 32.2 m, draught
11 m, water depth 14.3 m, open berth, first contact at the quarter point, angle 0,
PIANC WG33 (2002) chosen, a 700 kNm fender. The coefficients are those held in
hydrodynamics.fender_design; the arithmetic below is written out by hand from the
formulas it names and not read back from the module.
"""
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/code_sensitivity"

P02, W211, BS, EAU = "PIANC WG33 (2002)", "PIANC WG211 (2024)", "BS 6349-4:2014", "EAU 2012"
ROM, UFC, UEDA, IS = "ROM 2.0-11 (2012)", "UFC 4-152-01 (2017 C1)", "Ueda Cm (Japan), PIANC 2002 v and factor", \
    "IS 4651-3:1974 (withdrawn)"
M, L, B, T, D, X = 50_000.0, 190.0, 32.2, 11.0, 14.3, 47.5
CB = M / (1.025 * L * B * T)  # 0.724843
K = (0.19 * CB + 0.11) * L  # 47.067 m
ARM = L / 2 - X  # 47.5 m forward of mid-LBP
CE = (K**2 + (B / 2) ** 2) / (K**2 + ARM**2 + (B / 2) ** 2)  # 0.523067, angle 0: R cos(phi) = B / 2
CM = 1.8 - 0.3 * ((D - T) / T - 0.1) / 0.4  # 1.650 at a keel clearance of 0.3 T
VASCO = 1 + 2 * T / B  # 1.683230


def energy(v, cm, ce=CE, other=1.0):
    return 0.5 * M * v**2 * cm * ce * other


# UFC 4-152-01: velocity log-log between 30,000 LT (0.41 ft/s) and 50,000 LT (0.35 ft/s), moderate.
LT = M / 1.0160469088
V_UFC = 0.41 * (0.35 / 0.41) ** (math.log(LT / 30_000) / math.log(50_000 / 30_000)) * 0.3048
CE_UFC = K**2 / (ARM**2 + K**2)
F = 1.5 * CE_UFC * 0.95  # berthing coefficient Ce Cg Cd Cc below 0.6
CM0 = 1.3 + 1.5 * T / B
CM_UFC = CM0 + (F * (12.4 * (T / B) ** 0.3 - 50 * T / L) - CM0) * (T / D) ** 3.5
GAMMA_WG211 = 1.82 * (0.0605 * math.log(100) + 0.7207)
HAND = {  # code: fender rated energy needed, kNm
    P02: energy(0.119, CM) * 1.75,
    W211: energy(0.15, CM) * GAMMA_WG211 * 1.1,
    BS: energy(0.110, VASCO) * 1.75,
    EAU: energy(0.39 * (0.15 / 0.39) ** (math.log(8) / math.log(10)), CM) * 1.75,
    ROM: energy(0.15, CM, other=0.95) * 1.5,
    UFC: energy(V_UFC, CM_UFC, CE_UFC, 0.95) * 1.5,
}
SHOWN = {UEDA: energy(0.119, 1 + math.pi * T / (2 * CB * B)) * 1.75, IS: energy(0.20, VASCO, 0.5, 0.9)}
RATED = 700.0


def test_hand_values_as_printed():
    assert (CB, K, CE, CM) == pytest.approx((0.724843, 47.067, 0.523067, 1.650), abs=5e-4)
    printed = {P02: 534.704, W211: 971.246, BS: 466.084, EAU: 1022.426, ROM: 691.797, UFC: 569.017}
    for code, value in printed.items():
        assert HAND[code] == pytest.approx(value, abs=5e-4), code
    assert CM_UFC == pytest.approx(2.805100, abs=5e-7)
    assert SHOWN[UEDA] == pytest.approx(563.969, abs=5e-4) and SHOWN[IS] == pytest.approx(757.453, abs=5e-4)


def check(berth):
    rows = {r["code"]: r for r in berth["codes"]}
    assert set(rows) == set(HAND) | set(SHOWN)
    for code, value in HAND.items():
        r = rows[code]
        assert r["comparable"] is True
        assert r["value"] == pytest.approx(value, rel=1e-12), code
        assert r["verdict"] is (value <= RATED), code
        assert r["ratio_to_chosen"] == pytest.approx(value / HAND[P02], rel=1e-12), code
    for code, value in SHOWN.items():
        assert rows[code]["comparable"] is False and rows[code]["value"] == pytest.approx(value, rel=1e-12)
    assert rows[UFC]["main_cause"] == "added mass factor"
    assert {rows[c]["main_cause"] for c in (W211, BS, EAU, ROM)} == {"berthing velocity"}
    assert berth["most_onerous_code"] == EAU and berth["lowest"]["code"] == BS
    assert berth["spread_ratio"] == pytest.approx(HAND[EAU] / HAND[BS], rel=1e-12)
    assert berth["verdict_changes"] is True and berth["codes_with_another_verdict"] == [W211, EAU]


def test_delivered_results_match_hand():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    berth = results["berthing"]
    check(berth)
    # F7: the coaster is below the EAU velocity table, which is listed; the other methods run.
    small = berth["small_ship"]
    assert [u["code"] for u in small["unavailable"]] == [EAU] and "5,000 DWT" in small["unavailable"][0]["reason"]
    assert set(small["required_knm"]) == {P02, W211, BS, ROM, UFC}
    # BS 6349-4 has no depth term; the keel-clearance Cm is 1.8 at 0.1 T and 1.5 at 0.5 T and beyond.
    sweep = {p["water_depth_m"]: p["required_knm"] for p in berth["sweep"]}
    assert len({round(p[BS], 9) for p in sweep.values()}) == 1
    assert sweep[12.1][P02] == pytest.approx(HAND[P02] * 1.8 / CM, rel=1e-12)
    assert sweep[22.0][P02] == pytest.approx(HAND[P02] * 1.5 / CM, rel=1e-12)


def test_fresh_run_matches_hand():
    from digitalmodel.code_sensitivity import code_sensitivity

    r = code_sensitivity("berthing_energy", {"displacement_t": M, "dwt_t": 40_000.0, "lbp_m": L, "beam_m": B,
                                             "draft_m": T, "water_depth_m": D, "contact_x_from_bow_m": X,
                                             "fender_rated_energy_knm": RATED}, P02)
    check(r)


def test_report_binds_berthing_as_revision_f():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.5 Fender energy for one design ship" in html and "F7, fixed." in html
    assert "Table 17. Fender rated energy needed over water depth" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "F" in [entry["revision"] for entry in changes]


def _berthing_row(code, **updates):
    from digitalmodel.code_sensitivity import code_sensitivity

    inputs = dict(displacement_t=M, dwt_t=40_000.0, lbp_m=L, beam_m=B, draft_m=T,
                  water_depth_m=D, contact_x_from_bow_m=X, **updates)
    rows = code_sensitivity("berthing_energy", inputs, P02)["codes"]
    return next(row for row in rows if row["code"] == code)


def test_open_berth_and_fender_softness_are_independent():
    rom = _berthing_row(ROM, fender_deflection_m=0.15)
    assert rom["steps"]["berth configuration factor"]["value"] == 1.0
    assert rom["steps"]["softness factor"]["value"] == 0.9
    assert rom["value"] == pytest.approx(HAND[ROM] * 0.9)
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "open berth gives Cc = 1.0" in html
    assert "fender softness factor Cs = 1.0" in html


def test_ueda_uses_navigation_for_velocity():
    row = _berthing_row(UEDA, navigation="a")
    assert row["steps"]["berthing velocity"]["value"] == pytest.approx(0.057)
    assert row["value"] == pytest.approx(SHOWN[UEDA] * (0.057 / 0.119)**2)
    assert _berthing_row(UEDA, condition="favourable")["value"] == pytest.approx(SHOWN[UEDA])
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "PIANC 2002, BS 6349-4 and Ueda velocities come from <code>navigation</code>" in html

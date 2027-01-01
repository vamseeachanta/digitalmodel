# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7108)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_code_sensitivity_module_report.py"
REPORT = ROOT / "docs/reports/modules/code_sensitivity"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
D20, D10, ABS = ("DNVGL-RU-SHIP Pt.5 Ch.10 (2020)", "DNV Rules for Ships Pt.5 Ch.7 (2010)",
                 "ABS Steel Vessels Under 90 m (2014)")


def builder():
    spec = importlib.util.spec_from_file_location("code_sensitivity_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def factors(bp_t):
    """Hand factors of the three rules as tug.towline states them (Tb in kN for DNV 2020)."""
    tb_kn = bp_t * 9.80665
    k20 = 2.5 if tb_kn <= 200.0 else (2.625 - tb_kn / 1600.0 if tb_kn <= 1000.0 else 2.0)
    k10 = 3.0 if bp_t < 40.0 else (3.64 - 0.8 * bp_t / 50.0 if bp_t <= 90.0 else 2.2)
    return {D20: k20, D10: k10, ABS: 2.0}


def assert_oracle(data):
    i = data["inputs"]
    assert (i["bollard_pull_t"], i["dynamic_factor"], i["selected_mbl_t"]) == (60.0, 1.0, 150.0)
    assert i["chosen_code"] == D20
    rows = {r["code"]: r for r in data["codes"]}
    k = factors(60.0)
    close(k[D20], 2.625 - 588.399 / 1600.0)
    for code, factor in k.items():
        close(rows[code]["class_factor"], factor)
        close(rows[code]["design_load_t"], 60.0)
        close(rows[code]["value"], 60.0 * factor)
    close(rows[D10]["value"], 160.8)
    assert [rows[c]["verdict"] for c in (D20, D10, ABS)] == [True, False, True]  # 150 t line
    close(rows[D10]["ratio_to_chosen"], 160.8 / (60.0 * k[D20]))
    close(rows[ABS]["ratio_to_chosen"], 120.0 / (60.0 * k[D20]))
    assert rows[D20]["main_cause"] is None
    assert rows[D10]["main_cause"] == rows[ABS]["main_cause"] == "class factor on the design load"
    assert data["lowest"] == {"code": ABS, "value": 120.0}
    assert data["highest"]["code"] == D10
    close(data["spread_ratio"], 160.8 / 120.0)
    assert data["most_onerous_code"] == D10
    assert data["verdict_changes"] is True and data["codes_with_another_verdict"] == [D10]
    assert [n["code"] for n in data["not_comparable"]] == ["Lloyd's Register"]
    for p in data["sweep"]:
        hand = {c: p["bollard_pull_t"] * f for c, f in factors(p["bollard_pull_t"]).items()}
        for code, value in hand.items():
            close(p["required_mbl_t"][code], value)
        close(p["spread_ratio"], max(hand.values()) / min(hand.values()))
    assert set(data["wind_boolean_refusals"]) == {"speed_m_s", "period_s", "rho", "area_m2", "cf"}
    for name, message in data["wind_boolean_refusals"].items():
        assert message == f"{name} must be a finite number, not True"
    assert "no spread to show" in data["refusals"]["one_code"]
    assert "unknown code" in data["refusals"]["unknown_code"]
    assert "unknown inputs ['speed_kn']" in data["refusals"]["unknown_input"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["codes"][1]["value"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_report_describes_required_wall_input_check():
    from digitalmodel.code_sensitivity import REGISTRY

    with pytest.raises(ValueError, match="internal pressure"):
        REGISTRY["required_wall_thickness"].check_inputs(
            {"zone": "pipeline", "internal_pressure_mpa": 1, "external_pressure_mpa": 1}
        )
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<code>required_wall_thickness</code> checks" in page
    assert f"registers {len(REGISTRY)} comparisons" in page


def test_sweep_records_the_tied_minimum():
    sweep = builder().calculate()["sweep"]
    assert [p["bollard_pull_t"] for p in sweep] == [20, 40, 60, 90, 120]
    assert sweep[-1]["lowest"] == {"code": D20, "value": 240.0}
    assert sweep[-1]["required_mbl_t"][ABS] == 240.0


def test_missing_verdict_cannot_be_rendered_as_a_decision():
    report = builder()
    data = report.calculate()
    data["codes"][0]["verdict"] = None
    with pytest.raises(ValueError, match="verdict"):
        report.render(data)


NORSOK, J101_LOW, J101_HIGH = ("NORSOK M-001 Rev. 4 (2004)", "DNV-OS-J101 (2007), lower bound 0.3 mm/yr",
                               "DNV-OS-J101 (2007), upper bound 0.5 mm/yr")


def splash_hand(life_yr, coating="thin"):
    """Hand allowances as the adapter's docstring states the rules (mm).

    NORSOK M-001 4.3.4: (life - X) x 0.4 with X 5 yr (thin) or 10 yr (thick), at
    least 5 mm for a thin coating; DNV-OS-J101 Sec. 11 B200: 0.3 and 0.5 mm/yr
    over the life (coating credit 0).
    """
    x = 5.0 if coating == "thin" else 10.0
    norsok = (life_yr - x) * 0.4
    if coating == "thin":
        norsok = max(norsok, 5.0)
    return {NORSOK: norsok, J101_LOW: 0.3 * life_yr, J101_HIGH: 0.5 * life_yr}


def assert_splash_oracle(data):
    s = data["splash"]
    assert s["inputs"] == {"design_life_yr": 25.0, "coating": "thin", "provided_allowance_mm": 8.0}
    assert s["chosen_code"] == NORSOK
    rows = {r["code"]: r for r in s["codes"]}
    hand = splash_hand(25.0)
    assert hand == {NORSOK: 8.0, J101_LOW: 7.5, J101_HIGH: 12.5}
    for code, value in hand.items():
        close(rows[code]["value"], value)
    assert [rows[c]["verdict"] for c in (NORSOK, J101_LOW, J101_HIGH)] == [True, True, False]  # 8 mm
    close(rows[J101_LOW]["ratio_to_chosen"], 7.5 / 8.0)
    close(rows[J101_HIGH]["ratio_to_chosen"], 12.5 / 8.0)
    assert rows[J101_HIGH]["main_cause"] == "splash-zone corrosion rate"
    close(s["spread_ratio"], 12.5 / 7.5)
    assert s["most_onerous_code"] == J101_HIGH
    assert s["verdict_changes"] is True and s["codes_with_another_verdict"] == [J101_HIGH]
    for p in s["sweep"]:
        for code, value in splash_hand(p["design_life_yr"], p["coating"]).items():
            close(p["allowance_mm"][code], value)
    thick = {p["design_life_yr"]: p for p in s["thick_below_threshold"]}
    assert set(thick) == {15.0, 17.5}
    for p in thick.values():
        assert "cannot run this case" in p["refusal"]


def test_committed_splash_results_match_hand_calculation():
    assert_splash_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_splash_rules_are_register_assumptions_for_this_example():
    for row in builder().calculate_splash()["codes"]:
        assert row["basis"].startswith("Assumed for this example from corrosion_basis_register.yml")
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "assumed splash-zone rules from <code>corrosion_basis_register.yml</code>" in page
    for clause in ("4.3.4 splash allowance", "Sec. 11 B200 splash-zone rate"):
        assert "assumed" in page.split(clause)[1].split("</tr>")[0]


def test_splash_changelog_distinguishes_missing_minimum_from_no_requirement():
    from digitalmodel.corrosion_allowance.sources import load_register

    minimum = load_register()["norsok.splash.min_thick_coating"]
    assert minimum.value is None and minimum.clause_status == "to verify"
    assert splash_hand(20, "thick")[NORSOK] == 4.0
    fragment = ROOT / "changelog.d/7108-splash-allowance-report.md"
    history = fragment if fragment.exists() else ROOT / "CHANGELOG.md"
    entry = next(line for line in history.read_text(encoding="utf-8").splitlines()
                 if "splash_allowance" in line and "(#7108)" in line)
    assert "implementation applies no minimum" in entry and "register lacks" in entry


def test_api_replay_matches_splash_hand_calculation():
    assert_splash_oracle(builder().calculate())


def test_wrong_splash_value_fails_oracle():
    data = builder().calculate()
    data["splash"]["codes"][2]["value"] *= 1.001
    with pytest.raises(AssertionError):
        assert_splash_oracle(data)


API_2A, EC3 = "API RP 2A-WSD (21st edition)", "EN 1993-1-1 (2005)"


def tubular_hand(length_m, force_kn=4500.0, d=610.0, t=20.0, fy=355.0, e=210_000.0, gamma_f=1.35, alpha=0.21):
    """Hand column checks of one tube (N, mm, MPa).

    API RP 2A-WSD 3.2.2, Eq. 3.2.2-1 (KL/r < Cc): Fa = [1 - (KL/r)^2 / (2 Cc^2)] Fy / FS,
    FS = 5/3 + 3/8 (KL/r)/Cc - (KL/r)^3 / (8 Cc^3), Cc = (2 pi^2 E / Fy)^0.5, Eq. 3.2.2-2
    (KL/r >= Cc): Fa = 12 pi^2 E / (23 (KL/r)^2). EN 1993-1-1 6.3.1.2, eq. 6.49: chi =
    1 / (Phi + (Phi^2 - lambda^2)^0.5), Phi = 0.5 [1 + alpha (lambda - 0.2) + lambda^2],
    lambda = (KL/r) / (pi (E / fy)^0.5), curve a alpha = 0.21 (Table 6.1), gamma_M1 = 1.
    """
    import math

    di = d - 2 * t
    area = math.pi / 4 * (d**2 - di**2)
    radius = math.sqrt((d**2 + di**2) / 16)  # I / A of a tube
    sl = length_m * 1000 / radius
    cc = math.sqrt(2 * math.pi**2 * e / fy)
    if sl < cc:
        r = sl / cc
        fa = (1 - r**2 / 2) * fy / (5 / 3 + 3 * r / 8 - r**3 / 8)
    else:
        fa = 12 * math.pi**2 * e / (23 * sl**2)
    lam = sl / (math.pi * math.sqrt(e / fy))
    phi = 0.5 * (1 + alpha * (lam - 0.2) + lam**2)
    chi = min(1.0, 1 / (phi + math.sqrt(phi**2 - lam**2)))
    return {"area_mm2": area, "slenderness": sl, "cc": cc, "fa_mpa": fa, "chi": chi,
            API_2A: force_kn * 1000 / area / fa, EC3: gamma_f * force_kn * 1000 / (chi * area * fy)}


def assert_tubular_oracle(data):
    s = data["tubular"]
    assert s["inputs"] == {"outside_diameter_mm": 610.0, "wall_thickness_mm": 20.0, "effective_length_m": 20.0,
                           "yield_strength_mpa": 355.0, "axial_force_kn": 4500.0}
    assert s["chosen_code"] == API_2A
    h = tubular_hand(20.0)
    # Rounded hand figures of the worked example in section 5.3.
    assert round(h["area_mm2"], 1) == 37070.8 and round(h["slenderness"], 3) == 95.824
    assert round(h["cc"], 2) == 108.06 and round(h["fa_mpa"], 3) == 112.665 and round(h["chi"], 5) == 0.49685
    rows = {r["code"]: r for r in s["codes"]}
    for code in (API_2A, EC3):
        close(rows[code]["value"], h[code])
    close(rows[EC3]["chi"], h["chi"])
    close(rows[API_2A]["allowable_mpa"], h["fa_mpa"])
    assert [rows[c]["verdict"] for c in (API_2A, EC3)] == [False, True]
    close(rows[EC3]["ratio_to_chosen"], h[EC3] / h[API_2A])
    close(s["spread_ratio"], h[API_2A] / h[EC3])
    assert s["most_onerous_code"] == API_2A
    assert s["verdict_changes"] is True and s["codes_with_another_verdict"] == [EC3]
    assert [p["effective_length_m"] for p in s["sweep"]] == [10.0, 15.0, 20.0, 25.0, 30.0, 40.0]
    for p in s["sweep"]:
        hp = tubular_hand(p["effective_length_m"])
        for code in (API_2A, EC3):
            close(p["utilisation"][code], hp[code])
    assert s["class4"]["wall_thickness_mm"] == 8.0
    assert "class 4" in s["class4"]["reason"]


def test_committed_tubular_results_match_hand_calculation():
    assert_tubular_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_table_2_caps_short_column_resistance():
    # EN 1993-1-1 (2005) 6.3.1.2(1), Eq. 6.49. Without the cap this gives 0.99277.
    from digitalmodel.code_sensitivity.tubular_column import en_1993_1_1

    hand = tubular_hand(1.5, force_kn=9900)
    assert hand["chi"] == 1.0
    assert hand[EC3] == pytest.approx(1.01557, abs=5e-6)
    result = en_1993_1_1({**builder().TUBULAR["inputs"], "effective_length_m": 1.5, "axial_force_kn": 9900})
    close(result.value, hand[EC3])
    assert result.verdict is False
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    table = page.split('id="s3"')[1].split("</table>")[0]
    assert "chi = min(1.0, 1 / (Phi + (Phi^2 - lambda^2)^0.5))" in table


def test_class_4_tube_refers_to_shell_verification():
    thin = builder().calculate_tubular()["class4"]
    assert thin["wall_thickness_mm"] == 8.0
    assert "76.25" in thin["reason"]
    assert "shell verification under EN 1993-1-6" in thin["reason"]
    assert thin["reason"] in (REPORT / "index.html").read_text(encoding="utf-8")


def test_tubular_basis_locates_each_eurocode_equation():
    rows = builder().calculate_tubular()["codes"]
    basis = next(row["basis"] for row in rows if row["code"] == EC3)
    assert "6.3.1.1(3), eq. 6.47" in basis
    assert "6.3.1.2(1), eq. 6.49" in basis
    assert "6.3.1.3(1), eq. 6.50" in basis


def test_tubular_inventory_documents_grade_and_curve_selection():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_l,) = [c for c in changes if c["revision"] == "L"]
    assert "S460" in rev_l["change"] and "section 5.3" in rev_l["change"]
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "steel_grade" in page
    assert "S460NH" in page and "S460NLH" in page
    assert "440 MPa" in page and "curve a0" in page


def test_api_replay_matches_tubular_hand_calculation():
    assert_tubular_oracle(builder().calculate())


def test_wrong_tubular_value_fails_oracle():
    data = builder().calculate()
    data["tubular"]["codes"][1]["value"] *= 1.001
    with pytest.raises(AssertionError):
        assert_tubular_oracle(data)


CN301 = "DNV Classification Note 30.1"
C201 = "DNV-RP-C201"


def plate_hand(breadth_over_thickness=800.0 / 15.0, fy=355.0, e=210_000.0, nu=0.3, sigma=200.0, gamma=1.15):
    """Revision I hand calculation: simply supported plate, k = 4, both reduction formulas."""
    import math

    sigma_e = 4.0 * math.pi**2 * e / (12.0 * (1.0 - nu**2)) / breadth_over_thickness**2
    lam = math.sqrt(fy / sigma_e)
    fk_cn = fy / math.sqrt(1.0 + lam**4) if lam < 1.0 else fy / (math.sqrt(2.0) * lam)
    lam_p = 0.525 * breadth_over_thickness * math.sqrt(fy / e)
    cx = 1.0 if lam_p <= 0.673 else (lam_p - 0.22) / lam_p**2
    return {"sigma_e": sigma_e, "lambda": lam, "fk_cn": fk_cn, "lambda_p": lam_p, "cx": cx,
            CN301: sigma / (fk_cn / gamma), C201: sigma / (cx * fy / gamma)}


def assert_plate_oracle(data):
    """Revision I: 800 x 15 mm plate, f_y 355 MPa, 200 MPa applied, gamma_M 1.15, C201 chosen."""
    p = data["plate_buckling"]
    h = plate_hand()
    rows = {r["code"]: r for r in p["codes"]}
    close(rows[CN301]["elastic_buckling_stress_mpa"], h["sigma_e"])
    close(rows[CN301]["reduced_slenderness"], h["lambda"])
    close(rows[CN301]["characteristic_resistance_mpa"], h["fk_cn"])
    close(rows[C201]["reduced_slenderness"], h["lambda_p"])
    close(rows[C201]["characteristic_resistance_mpa"], h["cx"] * 355.0)
    for code in (CN301, C201):
        close(rows[code]["value"], h[code])
    assert [rows[c]["verdict"] for c in (CN301, C201)] == [False, True]
    close(p["spread_ratio"], h[CN301] / h[C201])
    assert p["most_onerous_code"] == CN301 and p["verdict_changes"] is True
    # The slenderness coefficients are 0.525 and sqrt(3 (1 - nu^2)) / pi.
    close(rows[CN301]["reduced_slenderness"] / rows[C201]["reduced_slenderness"],
          (3.0 * 0.91) ** 0.5 / 3.141592653589793 / 0.525)
    assert [s["breadth_over_thickness"] for s in p["sweep"]] == [40.0, 53.333333, 80.0]
    for s in p["sweep"]:
        hs = plate_hand(breadth_over_thickness=800.0 / s["thickness_mm"])
        for code in (CN301, C201):
            close(s["utilisation"][code], hs[code])
    assert p["refusals"]["thickness_mm"].startswith("thickness_mm must be less than breadth_mm")
    assert p["refusals"]["material_factor"].startswith("material_factor must be at least 1.0")


def test_committed_plate_results_match_hand_calculation():
    assert_plate_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_i,) = [c for c in changes if c["revision"] == "I"]
    assert "plate_buckling" in rev_i["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.8 Unstiffened plate in longitudinal compression (revision I)" in text
    assert "Table 21." in text and "Table 7d." in text
    assert "plate_buckling.py</code> (revision I)" in text


def test_plate_spread_includes_slenderness():
    h = plate_hand()
    # At the same slenderness above 1, the Note resistance is fy / (sqrt(2) * lambda_p).
    shared = h["cx"] * 2**0.5 * h["lambda_p"]
    assert shared == pytest.approx(1.143957703)
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"same slenderness gives a spread of {shared:.6f}" in text
    assert f"different slenderness coefficients raise it to {h[CN301] / h[C201]:.6f}" in text
    assert "formula alone" not in text


def test_plate_clause_is_assumed():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revision = next(c["change"] for c in changes if c["revision"] == "I")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    example = text.split("<h3>5.8 ")[1].split("<h3>5.9 ")[0]
    for section in (revision, example):
        assert "C201 Sec. 6.2 (assumed" in section


def test_revision_r_records_both_report_corrections():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (revision,) = [c for c in changes if c["revision"] == "R"]
    assert "revision I" in revision["change"] and "section 5.8" in revision["change"]
    assert "frequency" in revision["change"] and "section 5.9" in revision["change"]
    assert revision["change"] in (REPORT / "index.html").read_text(encoding="utf-8")


def test_plate_example_uses_the_unrounded_breadth_ratio():
    plate = plate_hand()
    factor = plate["sigma_e"] * (800 / 15) ** 2
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"{factor:,.1f} &times; 3.515625" in text
    assert "0.525 &times; (800 / 15)" in text


@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.ma.array(1.0, mask=True),
    np.nan, np.inf, None, np.timedelta64(1, "D"), np.datetime64("2027-01-01"),
    1 + 0j, "1.2x", 0, -1,
])
def test_render_refuses_invalid_plate_and_frequency_operands(value):
    report = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    plate, viv = data["plate_buckling"], data["viv"]
    chosen = next(r for r in viv["in_line"]["codes"] if r["code"] == viv["chosen_code"])
    for record, key in [
        (plate, "spread_ratio"),
        *((row, "reduced_slenderness") for row in plate["codes"]),
        (chosen, "natural_frequency_hz"),
        (viv, "fn_with_pi_squared_hz"),
    ]:
        original = record[key]
        record[key] = value
        with pytest.raises((TypeError, ValueError), match=key):
            report.render(data)
        record[key] = original


@pytest.mark.parametrize("code", [CN301, C201])
def test_shared_spread_requires_both_slendernesses_at_least_one(code):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    rows = {row["code"]: row for row in data["plate_buckling"]["codes"]}
    rows[code]["reduced_slenderness"] = 0.99
    with pytest.raises(ValueError, match="reduced_slenderness"):
        builder().render(data)


def test_render_refuses_a_spread_below_one():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["plate_buckling"]["spread_ratio"] = 0.99
    with pytest.raises(ValueError, match="spread_ratio"):
        builder().render(data)


def test_render_refuses_a_frequency_increase_described_as_a_drop():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["viv"]["fn_with_pi_squared_hz"] = 2
    with pytest.raises(ValueError, match="frequency drop"):
        builder().render(data)


def test_shared_spread_at_unit_slenderness_accepts_numpy_integers():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    plate = data["plate_buckling"]
    for row in plate["codes"]:
        row["reduced_slenderness"] = np.int32(1)
    text = builder().render(data)
    assert f"same slenderness gives a spread of {plate['spread_ratio']:.6f}" in text
    assert all(isinstance(r["reduced_slenderness"], np.int32) for r in plate["codes"])


def test_api_replay_matches_plate_hand_calculation():
    assert_plate_oracle(builder().calculate())


def test_wrong_plate_value_fails_oracle():
    data = builder().calculate()
    data["plate_buckling"]["codes"][0]["value"] *= 1.001
    with pytest.raises(AssertionError):
        assert_plate_oracle(data)

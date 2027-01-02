# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7105)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_floating_wind_module_report.py"
REPORT = ROOT / "docs/reports/modules/floating_wind"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("floating_wind_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_lcoe(d, i=0.02, n=20, cf=0.4, capex_kw=4000.0, opex_kw=100.0, mw=100.0):
    """Synthetic project by closed-form annuities (the engine sums year by year)."""
    kw = mw * 1000.0
    aep = mw * 8760.0 * cf
    energy = aep * (1 - (1 + d) ** -n) / d
    capex = capex_kw * kw
    opex = opex_kw * kw * (1 - ((1 + i) / (1 + d)) ** n) / (d - i)
    decom = 200.0 * kw * (1 + d) ** -n
    return {"aep_mwh": aep, "energy_discounted_mwh": energy, "capex_usd": capex,
            "opex_discounted_usd": opex, "decomex_discounted_usd": decom,
            "totex_discounted_usd": capex + opex + decom,
            "lcoe_usd_per_mwh": (capex + opex + decom) / energy}


def assert_result(result, expected):
    for key, value in expected.items():
        assert result[key] == pytest.approx(value, rel=1e-12), key
    split = result["capex_per_mwh"] + result["opex_per_mwh"] + result["decomex_per_mwh"]
    assert split == pytest.approx(result["lcoe_usd_per_mwh"], rel=1e-12)


def assert_oracle(data):
    w = data["worked"]
    assert w["capex_per_kw"] == 4000.0
    assert_result(w["result"], hand_lcoe(0.05))
    assert w["opex_year_20_usd"] == pytest.approx(100.0 * 100_000.0 * 1.02**19, rel=1e-12)
    for d, row in zip(data["inputs"]["discount_sweep"], data["discount_sweep"], strict=True):
        assert_result(row, hand_lcoe(d))
    # regression value of the packaged base case, which the module ties to its public source
    assert data["base_case"]["result"]["lcoe_usd_per_mwh"] == pytest.approx(184.0, abs=0.01)
    assert data["f1_boolean_life"].startswith("ValidationError")
    for key in ("f1_numpy_boolean_life", "f1_numpy_boolean_count", "f1_numpy_boolean_capacity_factor"):
        assert data[key].startswith("ValidationError"), key  # revision U, #7245 read
    assert_revision_b(data)


def assert_revision_b(data):
    """Revision B: reliability (H8) and scaling (H9) drivers on the synthetic project."""
    rel = data["reliability"]
    # H8: r = 0.5, phi = 0.93, lambda = 0.033: OPEX x (1 - 0.93 x 0.5), CF x (1 + lambda r / (1 - lambda)).
    opex = 100.0 * (1 - 0.93 * 0.5)
    cf = 0.4 * (1 + 0.033 * 0.5 / (1 - 0.033))
    assert rel["opex_per_kw_year"] == pytest.approx(53.5, rel=1e-12)
    assert rel["capacity_factor"] == pytest.approx(cf, rel=1e-12)
    assert_result(rel["result"], hand_lcoe(0.05, cf=cf, opex_kw=opex))
    # H9: reference 10 MW, 100 MW farm; target 20 MW x 10 (unit and farm ratios 0.5).
    # substructure 1000 x (0.5 + 0.5 x 0.5) = 750; installation 500 x (0.4 + 0.6 x 0.5) = 350;
    # OPEX 100 x (0.6 + 0.4 x 0.5) = 80; CAPEX 4000 - 250 - 150 = 3600 $/kW.
    sc = data["scaling"]
    assert sc["capex_per_kw"] == pytest.approx(3600.0, rel=1e-12)
    assert sc["opex_per_kw_year"] == pytest.approx(80.0, rel=1e-12)
    assert_result(sc["result"], hand_lcoe(0.05, capex_kw=3600.0, opex_kw=80.0, mw=200.0))
    assert sc["identity_lcoe"] == pytest.approx(hand_lcoe(0.05)["lcoe_usd_per_mwh"], rel=1e-12)
    # Regression values of the packaged calibration; the module ties them to its public source.
    deck = data["packaged_calibration"]
    assert deck["scale_20mw_x33"] == pytest.approx(161.9, abs=0.05)
    assert deck["scale_20mw_x25"] == pytest.approx(171.0, abs=0.05)
    for key, value in (("reliability_25", 173.0), ("reliability_50", 162.0), ("reliability_100", 139.0)):
        assert deck[key] == pytest.approx(value, rel=5e-3), key
    assert data["f6_boolean_count"].startswith("ValidationError")
    assert data["f7_boolean_reduction"].startswith("ValidationError")
    # Revision AD (#7324 after-merge read): NumPy booleans are refused too.
    for key in ("f7_numpy_boolean_reduction", "f7_numpy_boolean_opex_fraction"):
        assert data[key].startswith("ValidationError"), key
    assert_revision_c(data)


def hand_spar(d=15.0, t=120.0, steel=3000.0, rna=1017.0, tower=1263.0, hub=150.0, base=15.0):
    """H10: spar hydrostatics and natural periods from closed forms (rho 1025, g 9.80665)."""
    rho, g = 1025.0, 9.80665
    area = math.pi / 4 * d**2
    vol = area * t
    disp = rho * vol / 1000.0
    top = rna + tower
    top_cg = t + (rna * hub + tower * 0.5 * (base + hub)) / top
    ballast = disp - steel - top
    z = ((steel, 0.55 * t), (ballast, 0.05 * t), (top, top_cg))
    kg = sum(m * h for m, h in z) / disp
    gm = t / 2 + d**2 / (16 * t) - kg
    i55 = sum(m * (h - kg) ** 2 for m, h in z) + disp * (d / 4) ** 2
    heave = 2 * math.pi * math.sqrt(disp * 1000.0 * 1.9 / (rho * g * area))
    pitch = 2 * math.pi * math.sqrt(1.25 * i55 * 1000.0 / (rho * g * vol * gm))
    return {"displacement_t": disp, "ballast_mass_t": ballast, "KG_m": kg, "GM_m": gm,
            "heave_natural_period_s": heave, "pitch_natural_period_s": pitch,
            "pitch_radius_gyration_m": math.sqrt(i55 / disp)}


def daf(tn, tp, zeta=0.05):
    r = tn / tp
    return 1 / math.sqrt((1 - r * r) ** 2 + (2 * zeta * r) ** 2)


def assert_revision_c(data):
    """Revision C: the concept screen on the synthetic spar (H10)."""
    scr = data["screening"]
    hand = hand_spar()
    for key, value in hand.items():
        assert scr["properties"][key] == pytest.approx(value, rel=1e-12), key
    checks = {c["name"]: c for c in scr["checks"]}
    assert checks["stability"]["value"] == pytest.approx(hand["GM_m"], rel=1e-12)
    periods = (hand["heave_natural_period_s"], hand["pitch_natural_period_s"])
    worst = max(daf(tn, tp) for tn in periods for tp in (10.0, 14.0))
    assert checks["motion"]["value"] == pytest.approx(worst, rel=1e-12)
    assert checks["modal"]["value"] == pytest.approx(min(periods), rel=1e-12)
    assert checks["modal"]["margin"] == pytest.approx(min(periods) - 16.0, rel=1e-12)
    assert checks["mooring"]["value"] == pytest.approx(20.0, rel=1e-12)
    assert scr["passed"] is True
    for key in ("f8_infinite_tp", "f9_reversed_band", "f9_half_mooring"):
        assert scr[key].startswith("ValidationError"), key
    assert scr["f10_no_load_case"] == "ValueError: screen_concept needs at least one load case"
    assert_revision_d(data)
    assert_revision_e(data)
    assert_revision_f(data)
    assert_revision_g(data)


def hand_semi(n=3, d=12.5, r=40.0, t=20.0, hp=7.0, vp=10000.0, steel=4000.0,
              rna=1017.0, tower=1263.0, hub=150.0, base=15.0):
    """H11: semi-submersible hydrostatics and natural periods from closed forms."""
    rho, g = 1025.0, 9.80665
    a_col = math.pi / 4 * d**2
    v_col = n * a_col * (t - hp)
    vol = v_col + vp
    disp = rho * vol / 1000.0
    area = n * a_col
    i_wp = n * math.pi / 64 * d**4 + a_col * r**2 * n / 2
    kb = (vp * hp / 2 + v_col * (hp + (t - hp) / 2)) / vol
    top = rna + tower
    top_cg = t + (rna * hub + tower * 0.5 * (base + hub)) / top
    ballast = disp - steel - top
    z = ((steel, 0.45 * t), (ballast, 0.05 * t), (top, top_cg))
    kg = sum(m * h for m, h in z) / disp
    gm = kb + i_wp / vol - kg
    i55 = sum(m * (h - kg) ** 2 for m, h in z) + disp * (r / math.sqrt(2)) ** 2
    heave = 2 * math.pi * math.sqrt(disp * 1000.0 * 2.0 / (rho * g * area))
    pitch = 2 * math.pi * math.sqrt(1.4 * i55 * 1000.0 / (rho * g * vol * gm))
    return {"displacement_t": disp, "ballast_mass_t": ballast, "waterplane_area_m2": area,
            "KB_m": kb, "BM_m": i_wp / vol, "KG_m": kg, "GM_m": gm,
            "heave_natural_period_s": heave, "pitch_natural_period_s": pitch,
            "pitch_radius_gyration_m": math.sqrt(i55 / disp)}


def assert_revision_d(data):
    """Revision D: the semi-submersible floater worked by hand (H11) and F12, F13."""
    semi = data["semi"]
    hand = hand_semi()
    for key, value in hand.items():
        assert semi["properties"][key] == pytest.approx(value, rel=1e-12), key
    assert semi["properties"]["feasible"] is True
    checks = {c["name"]: c for c in semi["checks"]}
    assert checks["stability"]["value"] == pytest.approx(hand["GM_m"], rel=1e-12)
    periods = (hand["heave_natural_period_s"], hand["pitch_natural_period_s"])
    worst = max(daf(tn, tp) for tn in periods for tp in (10.0, 14.0))
    assert checks["motion"]["value"] == pytest.approx(worst, rel=1e-12)
    assert checks["mooring"]["value"] == pytest.approx(20.0, rel=1e-12)
    for key in ("f12_infinite_diameter", "f12_boolean_diameter", "f13_overlapping_columns"):
        assert semi[key].startswith("ValidationError"), key


def hand_tlp(n=4, d=10.0, r=30.0, t=25.0, hp=6.0, vp=8000.0, steel=3000.0, nt=4,
             ea=5.0e9, length=175.0, rna=1017.0, tower=1263.0, hub=150.0, base=15.0):
    """H12: TLP hydrostatics and the module's tendon periods from closed forms."""
    rho = 1025.0
    a_col = math.pi / 4 * d**2
    v_col = n * a_col * (t - hp)
    vol = v_col + vp
    disp = rho * vol / 1000.0
    i_wp = n * math.pi / 64 * d**4 + a_col * r**2 * n / 2
    kb = (vp * hp / 2 + v_col * (hp + (t - hp) / 2)) / vol
    top = rna + tower
    top_cg = t + (rna * hub + tower * 0.5 * (base + hub)) / top
    mass = steel + top
    kg = (steel * 0.45 * t + top * top_cg) / mass
    vertical = steel * top / mass * (top_cg - 0.45 * t)**2
    i55 = vertical + mass * (0.9 * r)**2
    k = nt * ea / length
    light = (steel + top) * 1000.0 * 1.3
    return {"displacement_t": disp, "ballast_mass_t": 0, "waterplane_area_m2": n * a_col,
            "tendon_pretension_kN": (disp - mass) * 9.80665,
            "KB_m": kb, "BM_m": i_wp / vol, "KG_m": kg, "GM_m": kb + i_wp / vol - kg,
            "heave_natural_period_s": 2 * math.pi * math.sqrt(light / k),
            "pitch_natural_period_s": 2 * math.pi * math.sqrt(1300 * i55 / (k * r**2 / 2)),
            "pitch_radius_gyration_m": math.sqrt(i55 / mass)}


def assert_revision_e(data):
    """Revision E: the TLP worked by hand (H12) and the F14 refusals of TLP."""
    tlp = data["tlp"]
    for key, value in hand_tlp().items():
        assert tlp["properties"][key] == pytest.approx(value, rel=1e-12), key
    assert tlp["properties"]["feasible"] is True
    assert tlp["properties"]["tendon_stabilised"] is True
    for key in ("f14_infinite_ea", "f14_boolean_diameter"):
        assert tlp[key].startswith("ValidationError"), key


def test_wrong_revision_e_value_fails_oracle():
    data = builder().calculate()
    data["tlp"]["properties"]["heave_natural_period_s"] /= math.sqrt(1.3)  # no heave added mass
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_report_records_revision_e():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>E</td>" in text and "[H12]" in text


def hand_barge(length=60.0, beam=50.0, t=10.0, cb=0.95, cwp=1.0, steel=3000.0, ca3=0.8,
               ca5=0.3, rna=1017.0, tower=1263.0, hub=150.0, base=15.0):
    """H13: barge hydrostatics and periods from closed forms."""
    rho, g = 1025.0, 9.80665
    vol = length * beam * t * cb
    disp = rho * vol / 1000.0
    awp = cwp * length * beam
    bm = cwp * length * beam**3 / 12 / vol
    top = rna + tower
    top_cg = t + (rna * hub + tower * 0.5 * (base + hub)) / top
    ballast = disp - steel - top
    z = ((steel, 0.50 * t), (ballast, 0.05 * t), (top, top_cg))
    kg = sum(m * h for m, h in z) / disp
    gm = t / 2 + bm - kg
    i55 = sum(m * (h - kg) ** 2 for m, h in z) + disp * length**2 / 12
    gm_pitch = t / 2 + cwp * beam * length**3 / 12 / vol - kg
    return {"displacement_t": disp, "ballast_mass_t": ballast, "waterplane_area_m2": awp,
            "KB_m": t / 2, "BM_m": bm, "KG_m": kg, "GM_m": gm,
            "heave_natural_period_s": 2 * math.pi * math.sqrt((1 + ca3) * disp * 1000.0 / (rho * g * awp)),
            "pitch_natural_period_s": 2 * math.pi * math.sqrt((1 + ca5) * i55 * 1000.0 / (rho * g * vol * gm_pitch)),
            "pitch_radius_gyration_m": math.sqrt(i55 / disp)}


def assert_revision_f(data):
    """Revision F: the barge worked by hand (H13) and the F14 refusals of the rest."""
    barge = data["barge"]
    for key, value in hand_barge().items():
        assert barge["properties"][key] == pytest.approx(value, rel=1e-12), key
    assert barge["properties"]["feasible"] is True
    for key in ("f14_barge_infinite_beam", "f14_barge_boolean_draft", "f14_spar_infinite_diameter",
                "f14_spar_boolean_draft", "f14_topside_infinite_hub", "f14_topside_boolean_rna"):
        assert barge[key].startswith("ValidationError"), key


def test_wrong_revision_f_value_fails_oracle():
    data = builder().calculate()
    data["barge"]["properties"]["heave_natural_period_s"] /= math.sqrt(1.8)  # no heave added mass
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_report_records_revision_f():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>F</td>" in text and "[H13]" in text and "F16, open" in text


def test_barge_summary_qualifies_box_assumptions():
    # A centred flooded opening changes displacement but preserves KB and the waterplane.
    volume = 60 * 50 * 10 - 10 * 50 * 3
    barge = hand_barge(cb=volume / (60 * 50 * 10))
    assert barge["KB_m"] == (30000 * 5 - 1500 * 5) / volume
    assert barge["BM_m"] * volume == pytest.approx(625000)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    summary = page.split("Revision F adds the barge.")[1].split("</p>")[0]
    assert "exact for a box" in summary and "assumptions for other hulls" in summary


def assert_revision_g(data):
    """Revision G: two sweep rows worked by hand (H14) and the F17-F19 refusals."""
    base = hand_lcoe(0.05)
    rows = {r["name"]: r for r in data["sweep"]["rows"]}
    sub = rows["substructure -25 %"]
    # CAPEX is linear in LCOE: -250 $/kW over 100,000 kW, divided by discounted energy.
    assert sub["delta_vs_base"] == pytest.approx(-250.0 * 100_000.0 / base["energy_discounted_mwh"], rel=1e-12)
    assert sub["pct_vs_base"] == pytest.approx(100.0 * sub["delta_vs_base"] / base["lcoe_usd_per_mwh"], rel=1e-12)
    cf = rows["capacity factor 0.45"]
    # Energy is proportional to the capacity factor; no cost depends on it.
    assert cf["lcoe_usd_per_mwh"] == pytest.approx(base["lcoe_usd_per_mwh"] * 0.40 / 0.45, rel=1e-12)
    sw = data["sweep"]
    for key in ("f17_capacity_factor", "f17_zero_discount", "f17_infinite_scale", "f18_boolean_value"):
        assert sw[key].startswith("ValidationError"), key
    assert sw["f19_fractional_life"].startswith("ValueError") and "whole number" in sw["f19_fractional_life"]


def test_wrong_revision_g_value_fails_oracle():
    data = builder().calculate()
    data["sweep"]["rows"][0]["delta_vs_base"] *= 0.75  # the scale applied twice
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_report_records_revision_g():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>G</td>" in text and "[H14]" in text and "F19, fixed" in text


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["result"]["opex_discounted_usd"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_revision_b_value_fails_oracle():
    data = builder().calculate()
    data["scaling"]["result"]["opex_discounted_usd"] *= 1.001
    with pytest.raises(AssertionError):
        assert_revision_b(data)


def test_wrong_revision_c_value_fails_oracle():
    data = builder().calculate()
    data["screening"]["properties"]["pitch_natural_period_s"] *= 1.001
    with pytest.raises(AssertionError):
        assert_revision_c(data)


def test_f12_distinguishes_infinite_steel_from_infinite_diameter():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    history = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revision = next(row["change"] for row in history if row["revision"] == "D")
    summary = page.split("Revision D adds the semi-submersible")[1].split("</p>")[0]
    finding = page.split("<b>F12, fixed (revision D).</b>")[1].split("</li>")[0]
    for passage in (revision, summary, finding):
        assert "infinite steel mass gave feasible=False" in passage
        assert "feasible=True" in passage
    assert "required ballast was −∞ t" in finding


def test_wrong_revision_d_value_fails_oracle():
    data = builder().calculate()
    data["semi"]["properties"]["GM_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_revision_d(data)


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


def assert_revision_h(data):
    """Revision H, tradespace: front and correlations by independent methods."""
    import statistics

    td = data["tradespace"]
    rec = td["records"]
    assert [r["case_id"] for r in rec] == [f"case_000{k}" for k in range(6)]
    assert [r["param_steel_mass_t"] for r in rec] == [2500.0, 2500.0, 3000.0, 3000.0, 3500.0, 3500.0]
    assert [r["param_draft"] for r in rec] == [110.0, 130.0] * 3
    for r in rec:
        assert r["steel_mass_t"] == r["param_steel_mass_t"]
    front = [a["case_id"] for a in rec if not any(
        b["steel_mass_t"] <= a["steel_mass_t"] and b["governing_margin"] >= a["governing_margin"]
        and (b["steel_mass_t"] < a["steel_mass_t"] or b["governing_margin"] > a["governing_margin"])
        for b in rec if b is not a)]
    assert td["front"] == front == ["case_0001", "case_0003", "case_0005"]
    cols = ["param_steel_mass_t", "param_draft", "governing_margin", "GM_m"]
    for a in cols:
        for b in cols:
            ref = statistics.correlation([r[a] for r in rec], [r[b] for r in rec])
            assert td["correlation"][a][b] == pytest.approx(ref, abs=1e-12)
    assert td["correlation"]["param_steel_mass_t"]["param_draft"] == pytest.approx(0.0, abs=1e-15)
    assert set(td["governing_checks"]) == {"motion"}
    assert td["f20_unknown_objective"].startswith("ValueError: unknown objective key(s) ['steel_mas']")
    assert td["f21_unknown_column"].startswith("ValueError: unknown column key(s) ['nope']")


def test_committed_revision_h_matches_independent_checks():
    assert_revision_h(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_h():
    assert_revision_h(builder().calculate())


def test_wrong_revision_h_value_fails_oracle():
    data = builder().calculate()
    data["tradespace"]["front"].append("case_0000")
    with pytest.raises(AssertionError):
        assert_revision_h(data)


def test_report_records_revision_h():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F20, fixed (revision H).</b>", "<b>F21, fixed (revision H).</b>",
                   "Table 5d.", "[H15]", "<td>H</td>"):
        assert marker in text


def assert_revision_i(data):
    """Revision I, tradespace_economics: LCOE per variant from the closed-form annuity."""
    te = data["tradespace_economics"]
    energy = 350_400.0 * (1.0 - 1.05 ** -20) / 0.05
    assert te["reference_steel_mass_t"] == pytest.approx(3000.0, rel=1e-12)
    base = te["base_lcoe_usd_per_mwh"]
    assert base == pytest.approx(data["worked"]["result"]["lcoe_usd_per_mwh"], rel=1e-12)
    for r in te["records"]:
        shift = 1000.0 * (r["steel_mass_t"] / 3000.0 - 1.0) * 100_000.0 / energy
        assert r["lcoe_usd_per_mwh"] == pytest.approx(base + shift, rel=1e-12)
    assert te["front"] == ["case_0001", "case_0003", "case_0005"]
    assert te["f22_nan_reference"].startswith("ValueError: reference_steel_mass_t")
    assert te["f22_inf_reference"].startswith("ValueError: reference_steel_mass_t")
    assert te["f23_unknown_objective"].startswith("ValueError: unknown objective key(s) ['steel_mas']")


def test_committed_revision_i_matches_hand_values():
    assert_revision_i(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_i():
    assert_revision_i(builder().calculate())


def test_wrong_revision_i_value_fails_oracle():
    data = builder().calculate()
    data["tradespace_economics"]["records"][0]["lcoe_usd_per_mwh"] *= 1.001
    with pytest.raises(AssertionError):
        assert_revision_i(data)


def test_report_records_revision_i():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F22, fixed (revision I).</b>", "<b>F23, fixed (revision I).</b>",
                   "Table 5e.", "[H16]", "<td>I</td>"):
        assert marker in text


def assert_revision_j(data):
    """Revision J, economics_report: the sheet cells from closed forms."""
    er = data["economics_report"]
    energy = 350_400.0 * (1.0 - 1.05 ** -20) / 0.05
    q = 1.02 / 1.05
    capex, opex, decomex = 400.0e6, 10.0e6 / 1.05 * (1.0 - q ** 20) / (1.0 - q), 20.0e6 / 1.05 ** 20
    totex = capex + opex + decomex
    assert er["sections"] == ["inputs", "capex", "totex", "provenance"]
    assert er["headline"] == f"${totex / energy:,.1f}/MWh"
    assert er["capex_rows"][-1] == ["Total overnight CAPEX", "4,000", "0.400"]
    assert er["totex_rows"] == [
        ["CAPEX (overnight)", f"{capex / 1e9:,.3f}", f"{capex / energy:,.1f}"],
        ["OPEX (discounted)", f"{opex / 1e9:,.3f}", f"{opex / energy:,.1f}"],
        ["DECOMEX (discounted)", f"{decomex / 1e9:,.3f}", f"{decomex / energy:,.1f}"],
        ["TOTEX / LCOE", f"{totex / 1e9:,.3f}", f"{totex / energy:,.1f}"],
    ]
    assert er["f24_other_result"].startswith("ValueError: result does not match compute_lcoe(econ)")


def test_committed_revision_j_matches_hand_values():
    assert_revision_j(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_j():
    assert_revision_j(builder().calculate())


def test_wrong_revision_j_value_fails_oracle():
    data = builder().calculate()
    data["economics_report"]["totex_rows"][1][2] = "33.7"
    with pytest.raises(AssertionError):
        assert_revision_j(data)


def test_report_records_revision_j():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F24, fixed (revision J).</b>", "Table 5f.", "[H17]", "<td>J</td>"):
        assert marker in text


def assert_revision_k(data):
    """Revision K, economics_workflow: the router summary from closed forms, F25 and F26."""
    ew = data["economics_workflow"]
    energy = 350_400.0 * (1.0 - 1.05 ** -20) / 0.05
    q = 1.02 / 1.05
    capex, opex, decomex = 400.0e6, 10.0e6 / 1.05 * (1.0 - q ** 20) / (1.0 - q), 20.0e6 / 1.05 ** 20
    lcoe = ew["summary"]["lcoe"]
    assert ew["summary"]["farm_capacity_mw"] == 100.0
    assert lcoe["capex_per_mwh"] == pytest.approx(capex / energy, abs=5e-4)
    assert lcoe["opex_per_mwh"] == pytest.approx(opex / energy, abs=5e-4)
    assert lcoe["decomex_per_mwh"] == pytest.approx(decomex / energy, abs=5e-4)
    assert lcoe["lcoe_usd_per_mwh"] == pytest.approx((capex + opex + decomex) / energy, abs=5e-4)
    assert ew["f25_unknown_key"].startswith("ValueError: floating_wind_economics: unknown key(s) ['reliablity']")
    assert ew["f26_empty_reliability"].startswith("ValidationError:")
    assert "failure_rate_reduction" in ew["f26_empty_reliability"]
    assert ew["f26_sensitivities_mapping"].startswith("ValueError: floating_wind_economics: sensitivities must be a list")


def test_committed_revision_k_matches_hand_values():
    assert_revision_k(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_k():
    assert_revision_k(builder().calculate())


def test_wrong_revision_k_value_fails_oracle():
    data = builder().calculate()
    data["economics_workflow"]["summary"]["lcoe"]["opex_per_mwh"] = 33.7
    with pytest.raises(AssertionError):
        assert_revision_k(data)


def test_report_records_revision_k():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "ignored unknown keys" in text
    for marker in ("<b>F25, fixed (revision K).</b>", "<b>F26, fixed (revision K).</b>",
                   "Table 5g.", "[H18]", "<td>K</td>"):
        assert marker in text


@pytest.mark.parametrize("artifact", ["results.json", "index.html"])
def test_revision_m_cost_confidence_description(artifact):
    text = (REPORT / artifact).read_text(encoding="utf-8")
    if artifact == "index.html":
        text = text.split('<script id="calculation" type="application/json">', 1)[1]
        text = text.split("</script>", 1)[0]
    criteria = json.loads(text)["qualification"]["criteria"]["criteria"]
    cost = next(c for c in criteria if c["key"] == "cost_confidence")
    assert cost["description"] == "Confidence in the cost basis used to calculate LCOE"


def assert_revision_n(data):
    """H21: learning factor 0.9^2 at 400 units, 10 % discount, LCOE drop by closed form."""
    sd = data["standardization"]
    assert sd["factor"] == pytest.approx(0.81, rel=1e-12)
    both = sd["capex_both"]
    assert both["substructure"] == pytest.approx(1000.0 * 0.81 * 0.90, rel=1e-12)
    assert both["installation"] == pytest.approx(500.0 * 0.81 * 0.90, rel=1e-12)
    assert both["development"] == pytest.approx(200.0 * 0.90, rel=1e-12)
    assert sd["capex_both_total_per_kw"] == pytest.approx(3573.5, rel=1e-12)
    assert sd["capex_learning"]["substructure"] == pytest.approx(810.0, rel=1e-12)
    base = hand_lcoe(0.05)
    assert sd["lcoe_both"] == pytest.approx(hand_lcoe(0.05, capex_kw=3573.5)["lcoe_usd_per_mwh"], rel=1e-9)
    drop = 426.5 * 100_000.0 / base["energy_discounted_mwh"]
    assert base["lcoe_usd_per_mwh"] - sd["lcoe_both"] == pytest.approx(drop, rel=1e-9)
    for key in ("f31_nan_units", "f31_infinite_units", "f31_boolean_units"):
        assert sd[key].startswith("ValueError: cumulative_units"), key
    for key in ("f32_boolean_rate", "f32_infinite_reference", "f33_repeated_component"):
        assert sd[key].startswith("ValidationError:"), key


def test_committed_revision_n_matches_hand_values():
    assert_revision_n(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_n():
    assert_revision_n(builder().calculate())


def test_wrong_revision_n_value_fails_oracle():
    data = builder().calculate()
    data["standardization"]["capex_both"]["substructure"] = 1000.0 * 0.81 * 0.81  # discount taken twice (F33)
    with pytest.raises(AssertionError):
        assert_revision_n(data)


def test_report_records_revision_n():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F31, fixed (revision N).</b>", "<b>F33, fixed (revision N).</b>",
                   "Table 5i.", "[H21]", "<td>N</td>"):
        assert marker in text


def assert_revision_o(data):
    """H22: grounded endpoint by hand, touchdown continuity, solve_catenary round trip.

    Spans and rises are stored rounded to 1e-9 m, so they are compared within 1e-9 m.
    """
    ca = data["catenary"]
    grounded, touchdown, suspended = ca["rows"]
    assert grounded["grounded_m"] == pytest.approx(300.0, rel=1e-12)
    assert grounded["x_m"] == pytest.approx(300.0 + 1000.0 * math.asinh(0.5) + 1.6, abs=1e-9)
    assert grounded["z_m"] == pytest.approx(1000.0 * (math.sqrt(1.25) - 1.0) + 0.25, abs=1e-9)
    # V = w L: no line on the seabed; x = (H/w) asinh(0.8) + H L / EA, z = (H/w)(sqrt(1.64) - 1) + w L^2 / (2 EA).
    assert touchdown["grounded_m"] == 0.0
    assert touchdown["x_m"] == pytest.approx(1000.0 * math.asinh(0.8) + 1.6, abs=1e-9)
    assert touchdown["z_m"] == pytest.approx(1000.0 * (math.sqrt(1.64) - 1.0) + 0.64, abs=1e-9)
    assert suspended["x_m"] < touchdown["x_m"] and suspended["z_m"] > touchdown["z_m"]
    assert ca["round_trip"]["h_n"] == pytest.approx(1.0e6, rel=1e-8)
    assert ca["round_trip"]["v_n"] == pytest.approx(1.2e6, rel=1e-8)
    for key in ("f34_boolean_tension", "f34_boolean_span", "f34_overflow"):
        assert ca[key].startswith("ValueError:"), key


def test_committed_revision_o_matches_hand_values():
    assert_revision_o(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_o():
    assert_revision_o(builder().calculate())


def test_wrong_revision_o_value_fails_oracle():
    data = builder().calculate()
    data["catenary"]["rows"][0]["x_m"] -= 300.0 * 1.6e6 / 5.0e8  # seabed part without its stretch
    with pytest.raises(AssertionError):
        assert_revision_o(data)


def test_report_records_revision_o():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    # Institutional source check in docs/benchmarks/catenary_closed_form/README.md.
    assert "NREL/TP-500-41958, Sec. 2.5" in text
    for marker in ("<b>F34, fixed (revision O).</b>", "Table 5j.", "[H22]", "<td>O</td>"):
        assert marker in text


def assert_revision_p(data):
    """H23: horizontal stiffness of the three-line spread from the closed-form partials.

    The module differentiates by central differences (step 0.01 m), so stiffnesses
    are compared within 1e-6 relative; they are stored rounded to 0.01 N/m.
    """
    sp = data["spread"]
    r = 0.5
    root = math.sqrt(1.0 + r * r)
    w, length, ea, v = 1000.0, 800.0, 5.0e8, 5.0e5
    dx_dh = math.asinh(r) / w - r / (w * root) + length / ea
    dx_dv = -1.0 / w + 1.0 / (w * root)
    dz_dh = (root - 1.0 - r * r / root) / w
    dz_dv = r / (w * root) + v / (ea * w)
    k_t = dz_dv / (dx_dh * dz_dv - dx_dv * dz_dh)
    k_hand = 1.5 * (k_t + 1.0e6 / sp["span_m"])
    assert sp["span_m"] == pytest.approx(300.0 + 1000.0 * math.asinh(0.5) + 1.6, abs=1e-9)
    assert sp["k11_n_per_m"] == pytest.approx(k_hand, rel=1e-6)
    assert sp["k22_n_per_m"] == pytest.approx(k_hand, rel=1e-6)
    assert abs(sp["k12_n_per_m"]) <= 0.01
    for key in ("f35_zero_step", "f35_boolean_angle"):
        assert sp[key].startswith("ValueError:"), key


def test_committed_revision_p_matches_hand_values():
    assert_revision_p(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_p():
    assert_revision_p(builder().calculate())


def test_wrong_revision_p_value_fails_oracle():
    data = builder().calculate()
    data["spread"]["k11_n_per_m"] -= 1.5 * 1.0e6 / data["spread"]["span_m"]  # without the turning term
    with pytest.raises(AssertionError):
        assert_revision_p(data)


def test_report_records_revision_p():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F35, fixed (revision P).</b>", "[H23]", "<td>P</td>"):
        assert marker in text


def assert_revision_q(data):
    """H24: still-water heave of the moored hull from the hand heave balance."""
    sq = data["still_water"]
    mass = (1025.0 * 9.80665 * 1.0e4 - 3 * 5.0e5 + 3.0e6 * 2.0) / 9.80665
    assert sq["mass_kg"] == pytest.approx(mass, abs=1e-5)
    assert sq["heave_m"] == pytest.approx(-2.0, abs=1e-8)
    assert abs(sq["surge_m"]) <= 1e-8
    assert abs(sq["pitch_deg"]) <= 1e-8
    assert sq["line_h_n"] == pytest.approx([1.0e6] * 3, rel=1e-8)
    assert sq["line_v_n"] == pytest.approx([5.0e5] * 3, rel=1e-8)
    for key in ("f36_zero_steps", "f36_repeated_free"):
        assert sq[key].startswith("ValueError:"), key


def test_committed_revision_q_matches_hand_values():
    assert_revision_q(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_q():
    assert_revision_q(builder().calculate())


def test_wrong_revision_q_value_fails_oracle():
    data = builder().calculate()
    data["still_water"]["heave_m"] = -1.5  # the heave without the line weight
    with pytest.raises(AssertionError):
        assert_revision_q(data)


def test_report_records_revision_q():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F36, fixed (revision Q).</b>", "[H24]", "<td>Q</td>"):
        assert marker in text


def assert_revision_r(data):
    """H25: full 6x6 stiffness of the spread from the closed-form line linearisation.

    Stored rounded to 0.1 N/m or N m/rad, so each entry is compared within 1e-6
    of its block's diagonal scale plus the 0.05 rounding.
    """
    import numpy as np

    k = np.array(data["spread_stiffness"]["k_matrix"])
    r = 0.5
    root = math.sqrt(1.0 + r * r)
    w, length, ea, h, v, rf, zf = 1000.0, 800.0, 5.0e8, 1.0e6, 5.0e5, 10.0, -15.0
    dx_dh = math.asinh(r) / w - r / (w * root) + length / ea
    dx_dv = -1.0 / w + 1.0 / (w * root)
    dz_dh = (root - 1.0 - r * r / root) / w
    dz_dv = r / (w * root) + v / (ea * w)
    det = dx_dh * dz_dv - dx_dv * dz_dh
    g = np.array([[dz_dv, -dx_dv], [-dz_dh, dx_dh]]) / det
    span = 300.0 + 1000.0 * math.asinh(0.5) + 1.6

    def skew(a):
        return np.array([[0.0, -a[2], a[1]], [a[2], 0.0, -a[0]], [-a[1], a[0], 0.0]])

    e_z = np.array([0.0, 0.0, 1.0])
    hand = np.zeros((6, 6))
    for a in np.radians([0.0, 120.0, 240.0]):
        u = np.array([math.cos(a), math.sin(a), 0.0])
        arm = np.array([rf * math.cos(a), rf * math.sin(a), zf])
        transverse = np.diag([1.0, 1.0, 0.0]) - np.outer(u, u)
        d_h = -g[0, 0] * u + g[0, 1] * e_z
        d_v = -g[1, 0] * u + g[1, 1] * e_z
        k_line = -(np.outer(u, d_h) - (h / span) * transverse - np.outer(e_z, d_v))
        hand[:3, :3] += k_line
        hand[:3, 3:] += -k_line @ skew(arm)
        hand[3:, :3] += skew(arm) @ k_line
        hand[3:, 3:] += -(skew(arm) @ k_line @ skew(arm) + skew(h * u - v * e_z) @ skew(arm))
    assert 3.0 * g[1, 1] == pytest.approx(22202.673, abs=1e-3)
    assert 3.0 * h * rf * (rf + span) / span == pytest.approx(30383233.863, abs=1e-3)
    k_t, k_w = hand[0, 0], hand[3, 3]
    scale = np.array([[k_t, math.sqrt(k_t * k_w)], [math.sqrt(k_t * k_w), k_w]])
    for bi in range(2):
        for bj in range(2):
            block = (slice(3 * bi, 3 * bi + 3), slice(3 * bj, 3 * bj + 3))
            assert np.max(np.abs(k[block] - hand[block])) <= 1e-6 * scale[bi, bj] + 0.05
    sr = data["spread_stiffness"]
    assert sr["int_q0_k33_n_per_m"] == pytest.approx(3.0 * g[1, 1], abs=0.05)
    for key in ("f37_boolean_q0", "f37_short_q0", "f37_nan_q0"):
        assert sr[key].startswith("ValueError: q0"), key


def test_committed_revision_r_matches_hand_values():
    assert_revision_r(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_r():
    assert_revision_r(builder().calculate())


@pytest.mark.parametrize("bad", [math.nan, 0.5])
def test_report_checks_raw_k12_before_rounding(monkeypatch, bad):
    from digitalmodel.floating_wind import fowt_static_checks as fs

    stiffness = fs.mooring_stiffness

    def corrupted(*args, **kwargs):
        k = stiffness(*args, **kwargs)
        k[0, 1] = bad  # H25 gives zero, with tolerance 0.141692 N/m.
        return k

    monkeypatch.setattr(fs, "mooring_stiffness", corrupted)
    with pytest.raises(ValueError, match="H25"):
        builder().calculate_spread_stiffness()


def test_wrong_revision_r_value_fails_oracle():
    data = builder().calculate()
    data["spread_stiffness"]["k_matrix"][5][5] /= 2.0  # yaw without the anchor-radius factor
    with pytest.raises(AssertionError):
        assert_revision_r(data)


def test_report_records_revision_r():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "an all-zero integer <code>q0</code>" in text
    assert "an all-zero integer q0" in (REPORT / "changes.json").read_text(encoding="utf-8")
    for marker in ("<b>F37, fixed (revision R).</b>", "[H25]", "Table 5k.", "<td>R</td>"):
        assert marker in text


def assert_revision_s(data):
    """H26: surge offset of the spread under 200 kN, from the independent bisection solve."""
    th = data["thrust"]
    assert th["surge_m"] == pytest.approx(1.464947, abs=1e-5)
    assert th["mooring_fx_n"] == pytest.approx(-2.0e5, rel=1e-6)
    assert th["line_h_n"][0] < 1.0e6 < th["line_h_n"][1]
    assert th["line_h_n"][1] == pytest.approx(th["line_h_n"][2], rel=1e-9)
    k11 = data["spread"]["k11_n_per_m"]
    assert th["small_surge_m"] == pytest.approx(1.0e3 / k11, rel=2e-3)
    for key in ("f38_nan_hub", "f38_boolean_hub"):
        assert th[key].startswith("ValueError: hub"), key


def test_committed_revision_s_matches_hand_values():
    assert_revision_s(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("calculate", ["calculate_thrust", "calculate_free_thrust"])
def test_boolean_hub_refused_before_array_conversion(calculate):
    report = builder()
    report.INPUTS["thrust"]["hub_m"] = [0, 0, True]
    with pytest.raises(ValueError, match="hub"):
        getattr(report, calculate)()


def test_f42_historical_mass_outcomes_at_the_origin():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "an infinite mass returned infinite total mass" in text
    assert "1 kg and −1 kg returned zero total mass" in text
    assert "Both cases gave NaN centre and inertia" in text


def test_api_replay_revision_s():
    assert_revision_s(builder().calculate())


def test_wrong_revision_s_value_fails_oracle():
    data = builder().calculate()
    data["thrust"]["surge_m"] = 2.0e5 / data["spread"]["k11_n_per_m"]  # the linear offset
    with pytest.raises(AssertionError):
        assert_revision_s(data)


def test_report_records_revision_s():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F38, fixed (revision S).</b>", "[H26]", "<td>S</td>"):
        assert marker in text


def assert_revision_t(data):
    """H27: surge, heave and pitch of the spread under 200 kN, from the hand Newton solve."""
    ft = data["free_thrust"]
    assert ft["surge_m"] == pytest.approx(1.739772, abs=1e-6)
    assert ft["heave_m"] == pytest.approx(-0.006778, abs=1e-6)
    assert ft["pitch_rad"] == pytest.approx(0.021725, abs=1e-6)
    assert ft["mooring_fx_n"] == pytest.approx(-2.0e5 * math.cos(ft["pitch_rad"]), rel=1e-6)
    # Freeing heave and pitch moves the hull further than the H26 held case.
    assert ft["surge_m"] > data["thrust"]["surge_m"]


def test_committed_revision_t_matches_hand_values():
    assert_revision_t(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_t():
    assert_revision_t(builder().calculate())


def test_wrong_revision_t_value_fails_oracle():
    data = builder().calculate()
    data["free_thrust"]["surge_m"] = data["thrust"]["surge_m"]  # the held-pitch offset
    with pytest.raises(AssertionError):
        assert_revision_t(data)


def test_report_records_revision_t():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("[H27]", "<td>T</td>", "Revision T adds"):
        assert marker in text


def test_h27_mean_upwind_shift():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    theta = 0.02172468531
    shifts = [1000 * (15 * math.sin(theta) + x * (1 - math.cos(theta))) for x in (10, -5, -5)]
    assert [round(s, 1) for s in shifts] == [328.2, 324.7, 324.7]
    assert f"mean upwind shift of {sum(shifts) / 3:.1f} mm" in text


def test_h27_pitch_moment_uses_rotated_arm_and_line_force():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "r<sub>i</sub> = R<sub>y</sub>(&theta;) f<sub>i</sub>" in text
    assert "F<sub>i</sub> = (H<sub>i</sub> u<sub>i,x</sub>" in text
    assert "(r<sub>i</sub> &times; F<sub>i</sub>)<sub>y</sub>" in text
    assert "full Newton steps" in text


def assert_revision_u(data):
    """H28: natural periods of the spread on the synthetic hull, from the closed forms."""
    volume = data["natural"]["volume_m3"]
    assert (1025 * volume - 10_000_000) * 9.80665 == pytest.approx(3 * 500_000, abs=0.01)
    nat = data["natural"]["periods_s"]
    assert nat["surge"] == pytest.approx(65.335495, rel=1e-6)
    assert nat["heave"] == pytest.approx(49.811293, rel=1e-6)
    assert nat["pitch"] == pytest.approx(24.052641, rel=1e-6)
    assert nat["yaw"] == pytest.approx(125.128545, rel=1e-6)
    # F40: heave and pitch are distinct modes on the stiff hull.
    f40 = data["natural"]["f40_periods_s"]
    assert f40["pitch"] < 10.0 < f40["heave"]
    assert data["natural"]["f39_zero_iterations"].startswith("ValueError: iterations")


def test_committed_revision_u_matches_hand_values():
    assert_revision_u(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_u():
    assert_revision_u(builder().calculate())


def test_wrong_revision_u_value_fails_oracle():
    data = builder().calculate()
    data["natural"]["periods_s"]["pitch"] = data["natural"]["periods_s"]["heave"]  # F40 label
    with pytest.raises(AssertionError):
        assert_revision_u(data)


def test_report_records_revision_u():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("[H28]", "<td>U</td>", "Revision U adds", "<b>F40, fixed (revision U).</b>"):
        assert marker in text


def test_f40_pitch_in_report_follows_coupled_mode():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    periods = data["natural"]["f40_periods_s"]
    assert periods["pitch"] == pytest.approx(2 * math.pi / math.sqrt(0.962287652), abs=1e-6)
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "6.4 s pitch" in text
    assert "6.6 s pitch" not in text
    periods["pitch"] = 7.25
    assert "7.2 s pitch" in builder().render(data)


def assert_revision_v(data):
    """H29: natural periods with a frequency-dependent added mass and an offset centre of mass."""
    from tests.floating_wind.test_fowt_natural_periods_frequency_7105 import hand_periods

    nat = data["natural_frequency"]
    hand = hand_periods(cog=tuple(nat["cog_m"]))
    for name in ("surge", "heave", "pitch", "yaw"):
        assert nat["periods_s"][name] == pytest.approx(hand[name], rel=1e-6), name
    assert nat["yaw_coupled_s"] == pytest.approx(hand["yaw_coupled"], rel=1e-6)
    assert nat["periods_s"]["surge"] == pytest.approx(66.471014, rel=1e-6)
    assert nat["periods_s"]["pitch"] == pytest.approx(23.865571, rel=1e-6)


def test_committed_revision_v_matches_hand_values():
    assert_revision_v(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_v():
    assert_revision_v(builder().calculate())


def test_wrong_revision_v_value_fails_oracle():
    data = builder().calculate()
    data["natural_frequency"]["periods_s"]["yaw"] = data["natural_frequency"]["yaw_coupled_s"]
    with pytest.raises(AssertionError):
        assert_revision_v(data)


def test_report_records_revision_v():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("[H29]", "<td>V</td>", "Revision V adds"):
        assert marker in text


def test_revision_letters_are_unique_and_f1_completion_is_revision_w():
    """Each revision letter is used once, in order; the F1 completion is W (#7765)."""
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    letters = [c["revision"] for c in changes]
    # After Z the letters run on as AA, AB, ... (revision AA, #7105).
    expected = [chr(ord("A") + k) if k < 26 else "A" + chr(ord("A") + k - 26)
                for k in range(len(letters))]
    assert letters == expected
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["W"].startswith("Completes F1.")
    assert by_letter["U"].startswith("Adds the natural periods")
    assert by_letter["M"].startswith("Adds the qualification gate")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "$1,989.78/MWh until revision W." in text
    assert "Revision W checks every numeric field" in text
    for old in ("M", "U"):
        assert f"until revision {old}." not in text and f"Revision {old} checks every" not in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision W completes F1" in readme and "Revision U completes F1" not in readme


def test_report_records_revision_x_f41_note():
    """F41 is fixed by a note in the natural-period result (revision X)."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    nfq = data["natural_frequency"]
    assert nfq["yaw_coupled_terms"] == ["M26", "M46"]
    assert nfq["yaw_coupling_note"].startswith("yaw is the uncoupled period")
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["X"].startswith("Fixes F41")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F41, fixed (revision X).</b>" in text
    assert "F41, open" not in text
    assert "<td>X</td>" in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision X fixes F41" in readme


def test_report_records_revision_y_coupled_lateral_periods():
    """Revision Y: the module solves the coupled sway-roll-yaw modes (#7105)."""
    from tests.floating_wind.test_fowt_sway_roll_yaw_coupled_7105 import hand_lateral

    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    nfq = data["natural_frequency"]
    hand = hand_lateral(cog=tuple(nfq["cog_m"]))
    for name in ("sway", "roll", "yaw"):
        assert nfq["coupled_periods_s"][name] == pytest.approx(hand[name], rel=1e-6), name
    assert nfq["coupled_periods_s"]["yaw"] == pytest.approx(nfq["yaw_coupled_s"], rel=1e-6)
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["Y"].startswith("Solves the coupled sway-roll-yaw")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>Y</td>" in text
    assert "still not solved by the module" not in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision Y solves the coupled sway-roll-yaw modes" in readme


def test_report_records_revision_z_six_dof_coupling():
    """Revision Z: the full 6x6 coupling; the H29 hull has no cross-block term (#7105)."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    nfq = data["natural_frequency"]
    assert nfq["coupled_6dof_basis"] == "blocks uncoupled"
    assert nfq["coupled_6dof_cross_terms"] == []
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["Z"].startswith("Adds the full 6x6 coupling")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>Z</td>" in text
    assert "full 6x6 coupling of surge-heave-pitch with sway-roll-yaw is not solved" not in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision Z adds the full 6x6 coupling" in readme


def test_report_records_revision_aa_flexible_body():
    """Revision AA: fowt_flexible_body against H30, and the F42 and F43 refusals (#7105)."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    fb = data["flexible_body"]
    assert fb["mass_kg"] == 8.0
    assert fb["centre_m"] == pytest.approx([3.0, 3.0, 0.0], abs=1e-9)
    assert fb["inertia_kg_m2"] == [[25.0, -24.0, 0.0], [-24.0, 25.0, 0.0], [0.0, 0.0, 49.0]]
    tw = data["inputs"]["flexible_body"]["tower"]
    s = math.sin(math.radians(tw["hull_angle_deg"]))
    q, p = tw["mass_per_length_kg_per_m"] * 9.80665 * s, tw["rna_mass_kg"] * 9.80665 * s
    length, ei = tw["length_m"], tw["ei_n_m2"]
    delta = q * length ** 4 / (8 * ei) + p * length ** 3 / (3 * ei)
    theta = q * length ** 3 / (6 * ei) + p * length ** 2 / (2 * ei)
    assert fb["pitched"]["top_displacement_x"] == pytest.approx(delta, rel=1e-3)
    assert fb["pitched"]["top_rotation_about_y"] == pytest.approx(theta, rel=1e-3)
    assert fb["rolled"]["top_displacement_y"] == pytest.approx(-delta, rel=1e-3)
    assert fb["rolled"]["top_rotation_about_x"] == pytest.approx(theta, rel=1e-3)
    for key in ("f42_nan_mass", "f42_no_parts", "f43_negative_steps", "f43_boolean_rotation"):
        assert fb[key].startswith("ValueError: "), key
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["AA"].startswith("Adds fowt_flexible_body")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>AA</td>" in text
    assert "F43, fixed (revision AA)" in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision AA adds `fowt_flexible_body`" in readme


def test_report_records_revision_ab_platform_builder():
    """Revision AB: the F44 refusal of an unknown builder in platform_cases (#7105, #8323)."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    pb = data["platform_builder"]
    assert pb["builders"] == ["iea15", "oc4"]
    assert pb["known_builds"] == {"iea15": "built", "oc4": "built"}
    for key in ("f44_orcaflex_on_oc4", "f44_upper_case_iea15"):
        assert pb[key].startswith("ValueError: case builder must be one of"), key
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["AB"].startswith("Records F44")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>AB</td>" in text
    assert "F44, fixed (revision AB)" in text
    assert "<code>to_modular_spec</code> builds modular specs only for iea15 and oc4." in text
    assert "<code>None</code> marks a neutral-only case" in text
    assert "or None" not in pb["f44_orcaflex_on_oc4"]
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision AB records F44" in readme


def test_report_records_revision_ac_mass_basis_disposition():
    """Revision AC: the F45 iea15_mass_basis sentence follows its own flags (#7105)."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    mb = data["mass_basis_disposition"]
    packaged = mb["packaged"]
    assert packaged["deviation"] > 0.0
    assert not packaged["draft_at_model_mass_within_tolerance"]
    assert packaged["draft_at_published_mass_within_tolerance"]
    assert "outside the 0.05 m draft tolerance" in packaged["disposition"]
    equal = mb["f45_published_equal_to_model"]
    assert equal["published_system_mass"] == packaged["published_system_mass"]
    assert equal["deviation"] == 0
    assert equal["draft_at_published_mass_within_tolerance"]
    assert "also inside it" in equal["disposition"]
    above = mb["f45_published_one_percent_above_model"]
    assert above["deviation"] < 0.0
    assert f"{100.0 * -above['deviation']:.2f} % below" in above["disposition"]
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["AC"].startswith("Fixes F45")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>AC</td>" in text
    assert "F45, fixed (revision AC)" in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision AC fixes F45" in readme


def test_report_records_revision_ad_numpy_boolean_reliability():
    """Revision AD: F7 completed, NumPy booleans refused (#7324 after-merge read)."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for key, field in (("f7_boolean_reduction", "failure_rate_reduction"),
                       ("f7_numpy_boolean_reduction", "failure_rate_reduction"),
                       ("f7_numpy_boolean_opex_fraction", "failure_related_opex_fraction")):
        assert data[key].startswith(
            f"ValidationError: Value error, {field} must be a real scalar"), key
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_letter = {c["revision"]: c["change"] for c in changes}
    assert by_letter["AD"].startswith("Completes F7")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>AD</td>" in text
    assert "Revision AD checks all three coefficients" in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision AD completes F7" in readme
    assert "zero-dimensional numeric arrays" in by_letter["AD"]
    # Packaged case per kW. Discount 25 years of escalating OPEX and flat energy.
    annuity = (1 - 1.06**-25) / 0.06
    opex_factor = (1 - (1.03 / 1.06)**25) / 0.03
    for reduction, fraction in ((1.0, 0.93), (0.5, 1.0)):
        cost = 7854 + 140 * (1 - reduction * fraction) * opex_factor + 250 / 1.06**25
        energy = 4.38 * (1 + 0.033 * reduction / 0.967) * annuity
        assert f"${cost / energy:.2f}/MWh" in text


def test_report_records_revision_af_oc3_member_drag():
    """Revision AF: OC3 member drag against a closed-form hand integral (H31), F46 and F47."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    oc3 = data["oc3_spec"]
    # H31: 0.5 rho Cd int D dz and 0.5 rho Cd int D |z|^3 dz over the three members,
    # 9.4 m from z = -120 to -12 m, a linear taper to 6.5 m at -4 m, 6.5 m to the surface.
    k = 0.5 * 1.025 * 0.6
    area = 9.4 * 108.0 + 8.0 * (9.4 + 6.5) / 2.0 + 6.5 * 4.0
    # taper D(s) = 5.05 + 0.3625 s for s = -z in [4, 12]
    taper = 5.05 * (12.0**4 - 4.0**4) / 4.0 + 0.3625 * (12.0**5 - 4.0**5) / 5.0
    inertia = 9.4 * (120.0**4 - 12.0**4) / 4.0 + taper + 6.5 * 4.0**4 / 4.0
    assert oc3["water_density_te_m3"] == 1.025 and oc3["cd"] == 0.6
    assert oc3["quadratic_damping"] == pytest.approx(
        [k * area, k * area, 0.0, k * inertia, k * inertia, 0.0], rel=1e-12, abs=0.0)
    assert oc3["linear_damping"] == [100.0, 100.0, 130.0, 0.0, 0.0, 13000.0]
    for key in ("f46_nan_density", "f46_negative_cd", "f46_zero_diameter", "f47_negative_damping"):
        assert oc3[key].startswith("ValueError: "), key
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revisions = [c["revision"] for c in changes]
    af = changes[revisions.index("AF")]
    assert revisions[revisions.index("AF"):revisions.index("AF") + 3] == ["AF", "AG", "AH"]
    assert af["change"].startswith("Adds the OC3 spar builder")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>AF</td>" in text
    assert "F46, fixed (revision AF)" in text and "F47, fixed (revision AF)" in text
    assert "[H31]" in text
    assert f"{k * inertia:,.4f} kN&middot;m/(rad/s)" in text
    assert "negative water density, drag coefficient, diameter or joint elevation" not in af["change"]
    assert "Morison.f90" in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision AF adds the OC3 spar builder" in readme


def assert_revision_ai(data):
    """Revision AI: ITI barge and MIT/NREL TLP member drag against closed forms (H32)."""
    # H32: one vertical cylinder from z = -h to 0 on the hull axis, so
    # 0.5 rho Cd D h (surge, sway) and 0.5 rho Cd D h^4 / 4 (roll, pitch).
    for key, cd, diameter, depth in (("iti_barge", 1.0, 45.1352, 4.0),
                                     ("mit_nrel_tlp", 0.6, 18.0, 47.89)):
        row = data["barge_tlp_specs"][key]
        k = 0.5 * 1.025 * cd
        surge, pitch = k * diameter * depth, k * diameter * depth**4 / 4.0
        assert row["water_density_te_m3"] == 1.025 and row["cd"] == cd, key
        assert row["diameter_m"] == diameter and row["draft_m"] == depth, key
        assert row["member_drag"] == pytest.approx(
            [surge, surge, 0.0, pitch, pitch, 0.0], rel=1e-12, abs=0.0), key
        # AddBQuad and AddBLin are zero in the source, so the hull carries the drag alone.
        assert row["quadratic_damping"] == pytest.approx(row["member_drag"], rel=1e-15, abs=0.0), key
        assert row["linear_damping"] == [0.0] * 6, key
        assert row["axial_drag_coefficient"] == 1.0, key
        assert row["nonzero_addclin"].startswith("ValueError: non-zero AddCLin"), key


def test_committed_revision_ai_barge_tlp_member_drag():
    assert_revision_ai(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    ai = changes[[c["revision"] for c in changes].index("AI")]
    assert ai["change"].startswith("Adds the ITI barge and MIT/NREL TLP builders")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>AI</td>" in text and "[H32]" in text
    assert "1,480.4346 kN&middot;m/(rad/s)<sup>2</sup>" in text
    assert "7,278,417.8078 kN&middot;m/(rad/s)<sup>2</sup>" in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision AI adds the ITI barge and MIT/NREL TLP builders" in readme


def test_api_replay_revision_ai():
    assert_revision_ai(builder().calculate())


def test_wrong_revision_ai_drag_fails_oracle():
    data = builder().calculate()
    data["barge_tlp_specs"]["mit_nrel_tlp"]["member_drag"][4] *= 1.0 + 1e-9
    with pytest.raises(AssertionError):
        assert_revision_ai(data)


# H33: the four OC4 components held in fowt-oc4/basis.yml (mass kg, centre m,
# principal inertia kg m^2 about the component centre): Robertson et al. (2014)
# Table 3-3 platform with ballast; ElastoDyn tower, nacelle and rotor.
OC4_COMPONENTS = (
    (13473000.0, (0.0, -13.46), (6827000000.0, 6827000000.0, 12260000000.0)),
    (249718.00279999996, (0.0, 43.23885702850096), (121693146.71091993, 121693146.71091993, 0.0)),
    (240000.0, (1.9, 89.35), (1741490.0, 1741490.0, 1741490.0)),
    (109606.48991791577, (-5.460899345352782, 90.04032678537449),
     (38478043.84292657, 19239021.921463285, 19239021.921463285)),
)


def assert_revision_aj(data):
    """Revision AJ: OC4 whole-system mass, centre and inertia by hand (H33)."""
    row = data["oc4_spec_mass"]
    mass = sum(m for m, _, _ in OC4_COMPONENTS)
    x = sum(m * c[0] for m, c, _ in OC4_COMPONENTS) / mass
    z = sum(m * c[1] for m, c, _ in OC4_COMPONENTS) / mass
    ixx = sum(i[0] + m * (c[1] - z) ** 2 for m, c, i in OC4_COMPONENTS)
    iyy = sum(i[1] + m * ((c[0] - x) ** 2 + (c[1] - z) ** 2) for m, c, i in OC4_COMPONENTS)
    izz = sum(i[2] + m * (c[0] - x) ** 2 for m, c, i in OC4_COMPONENTS)
    ixz = -sum(m * (c[0] - x) * (c[1] - z) for m, c, i in OC4_COMPONENTS)
    assert mass == pytest.approx(14072324.4927, rel=1e-11)
    # The spec writes tonnes and t m^2.
    assert row["mass_te"] == pytest.approx(mass / 1000.0, rel=1e-12, abs=0.0)
    assert row["centre_of_mass_m"] == pytest.approx([x, 0.0, z], rel=1e-12, abs=1e-15)
    tensor = [[ixx, 0.0, ixz], [0.0, iyy, 0.0], [ixz, 0.0, izz]]
    for got, want in zip(row["inertia_te_m2"], tensor):
        assert got == pytest.approx([v / 1000.0 for v in want], rel=1e-9, abs=1e-9)
    # The rotor overhang upwind outweighs the nacelle offset downwind: the centre is upwind.
    assert row["centre_of_mass_m"][0] < 0.0 and row["inertia_te_m2"][0][2] > 0.0
    assert row["components"] == 4


def test_committed_revision_aj_oc4_mass():
    assert_revision_aj(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert changes[-1]["revision"] == "AJ"
    assert changes[-1]["change"].startswith("Adds the OC4-DeepCwind builder")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>AJ</td>" in text and "[H33]" in text
    assert "14,072.324493 t" in text
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "Revision AJ adds the OC4-DeepCwind builder" in readme


def test_api_replay_revision_aj():
    assert_revision_aj(builder().calculate())


def test_wrong_revision_aj_inertia_fails_oracle():
    data = builder().calculate()
    data["oc4_spec_mass"]["inertia_te_m2"][0][2] *= -1.0
    with pytest.raises(AssertionError):
        assert_revision_aj(data)


OPERATIONAL = {"name": "operational", "hs_m": 3.0, "tp_s": 10.0, "steady_load_kN": 1500.0}


def assert_revision_ae(data):
    """Revision AE: the trade-space margins name their one sea state (#7660 read)."""
    assert data["inputs"]["tradespace"]["load_case"] == "operational"
    assert data["tradespace"]["load_case"] == OPERATIONAL
    # Revision C used two sea states; the trade space uses only the first.
    assert [c["tp_s"] for c in data["inputs"]["load_cases"]] == [10.0, 14.0]


def test_committed_revision_ae_records_tradespace_load_case():
    assert_revision_ae(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_revision_ae():
    assert_revision_ae(builder().calculate())


def test_wrong_revision_ae_load_case_fails_oracle():
    data = builder().calculate()
    data["tradespace"]["load_case"] = dict(OPERATIONAL, tp_s=14.0)
    with pytest.raises(AssertionError):
        assert_revision_ae(data)


def test_f11_limits_motion_claim_to_worked_spar():
    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
    from digitalmodel.floating_wind.screening import LoadCase, screen_concept

    # The same topside with a larger diameter clears the band but fails motion.
    spar = {"diameter": 25.0, "draft": 110.0, "steel_mass_t": 3000.0}
    case = LoadCase(name="severe", hs_m=5.0, tp_s=14.0)
    result = screen_concept("spar", spar, [], IEA_15MW_RNA, [case])
    checks = {c.name: c for c in result.variants[0].checks}
    assert checks["modal"].passed and not checks["motion"].passed
    # H10 proxy at Tn = 16.2998 s and 5% damping.
    assert checks["motion"].value == pytest.approx(daf(16.2998, 14), rel=3e-5)
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    f11 = text.split("F11, open.", 1)[1].split("</li>", 1)[0]
    assert "H10" in f11 and "0.2711" in f11


def test_report_states_tradespace_sea_state():
    """Section 2, H15 and the Table 5d caption say the margins are Tp 10 s only."""
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    sec2 = text[text.index("<p>Revision H adds the trade space."):]
    sec2 = sec2[:sec2.index("</p>")]
    h15 = text[text.index("<p>[H15] Trade space."):]
    h15 = h15[:h15.index("</p>")]
    cap = text[text.index("Table 5d. Spar sweep"):]
    cap = cap[:cap.index("</p>")]
    for part in (sec2, h15, cap):
        assert "operational sea state only" in part or "operational load case only" in part
        assert "Hs 3 m, Tp 10 s" in part
        assert "Tp 14 s" in part
    assert "<td>AE</td>" in text
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert {c["revision"]: c["change"] for c in changes}["AE"].startswith("States the sea state")
    assert "Revision AE states" in (REPORT / "README.md").read_text(encoding="utf-8")


def test_tradespace_load_case_must_name_one_case(monkeypatch):
    mod = builder()
    monkeypatch.setitem(mod.INPUTS["tradespace"], "load_case", "storm")
    with pytest.raises(ValueError, match="storm"):
        mod.tradespace_load_case()


def test_tradespace_refuses_duplicate_case():
    mod = builder()
    mod.INPUTS["load_cases"].append(dict(OPERATIONAL))
    with pytest.raises(ValueError, match="exactly one"):
        mod.tradespace_load_case()


@pytest.mark.parametrize("field", ["hs_m", "tp_s", "steady_load_kN"])
def test_tradespace_refuses_invalid_case_numbers(field):
    import numpy as np

    mod = builder()
    case = mod.INPUTS["load_cases"][0]
    for bad in (np.bool_(True), "10", True, None, math.nan, math.inf, "", -1):
        case[field] = bad
        with pytest.raises(ValueError, match=field):
            mod.tradespace_load_case()
    case[field] = 0
    if field == "steady_load_kN":
        assert mod.tradespace_load_case()[field] == 0
    else:
        with pytest.raises(ValueError, match=field):
            mod.tradespace_load_case()


def test_render_refuses_severe_case_under_operational_caption():
    mod = builder()
    mod.INPUTS["tradespace"]["load_case"] = "severe"
    data = mod.calculate()
    assert data["tradespace"]["load_case"]["tp_s"] == 14.0
    with pytest.raises(ValueError, match="operational"):
        mod.render(data)


def test_render_refuses_mismatched_tradespace_record():
    mod = builder()
    data = mod.calculate()
    data["tradespace"]["load_case"]["tp_s"] = 14.0
    with pytest.raises(ValueError, match="operational"):
        mod.render(data)

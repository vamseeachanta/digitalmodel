# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the foam_system module report (#7993).

Expected values are the hand calculations H1 to H9 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_foam_system_module_report.py"
REPORT = ROOT / "docs/reports/modules/foam_system"
EXACT = {"rel": 1e-12, "abs": 0}
G = 9.80665


def builder():
    spec = importlib.util.spec_from_file_location("foam_system_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hazen_williams(q_lpm, length_m, d_mm, c=120.0):
    return 10.67 * length_m * (q_lpm / 60000.0) ** 1.852 / (c ** 1.852 * (d_mm / 1000.0) ** 4.87)


def assert_hand_values(data):
    d, c, n = data["demand"], data["concentrate"], data["network"]
    # H1: 400 x 6.5 governs; + 2 x 400 hose; sum policy 1950 + 2600 + 800.
    assert d["governing_area"] == "drill floor"
    assert d["governing_area_flow_lpm"] == pytest.approx(2600.0, **EXACT)
    assert d["hose_flow_lpm"] == pytest.approx(800.0, **EXACT)
    assert d["design_solution_flow_lpm"] == pytest.approx(3400.0, **EXACT)
    assert d["sum_policy_design_flow_lpm"] == pytest.approx(5350.0, **EXACT)
    # H2: 39 000 L x 0.03; 800 x 20 x 0.03; 100 % reserve; 3400 x 0.03.
    assert c["area_l"] == pytest.approx(1170.0, **EXACT)
    assert c["hose_l"] == pytest.approx(480.0, **EXACT)
    assert c["base_l"] == pytest.approx(1650.0, **EXACT)
    assert c["reserve_l"] == pytest.approx(1650.0, **EXACT)
    assert c["total_l"] == pytest.approx(3300.0, **EXACT)
    assert c["injection_lpm"] == pytest.approx(102.0, **EXACT)
    # F4 (corrected): no hose list takes the demand's hoses, so the total stays 3300.
    assert c["total_hose_list_defaulted_F4_l"] == pytest.approx(3300.0, **EXACT)
    # F5 (corrected): the drill floor governs both flow and volume, so no warning.
    assert c["concentrate_area_F5"] == "drill floor"
    assert c["warnings_F5"] == []
    # H3: 3400 / 4000.
    assert data["proportioner"]["utilization_percent"] == pytest.approx(85.0, **EXACT)
    assert data["proportioner"]["ok"] is True
    # H4: Hazen-Williams per run, static lift and p / (rho g).
    runs = n["runs"]
    hw = {"J1": hazen_williams(3400, 100, 200), "HELIDECK": hazen_williams(1950, 50, 150),
          "HOSE": hazen_williams(1450, 60, 100)}
    for node, flow in (("J1", 3400.0), ("HELIDECK", 1950.0), ("HOSE", 1450.0)):
        assert runs[node]["flow_lpm"] == pytest.approx(flow, **EXACT)
        assert runs[node]["headloss_m"] == pytest.approx(hw[node], **EXACT)
    assert hw["J1"] == pytest.approx(1.8736, abs=1e-4)
    assert hw["HELIDECK"] == pytest.approx(1.3581, abs=1e-4)
    assert hw["HOSE"] == pytest.approx(6.7825, abs=1e-4)
    heli = hw["J1"] + hw["HELIDECK"] + 25.0 + 7e5 / (1000 * G)
    hose = hw["J1"] + hw["HOSE"] + 10.0 + 5e5 / (1000 * G)
    t = n["terminals"]
    assert t["HELIDECK"]["required_pump_head_m"] == pytest.approx(heli, **EXACT)
    assert t["HOSE"]["required_pump_head_m"] == pytest.approx(hose, **EXACT)
    assert heli == pytest.approx(99.612, abs=1e-3)
    assert n["governing_terminal"] == "HELIDECK"
    assert n["head_margin_m"] == pytest.approx(120.0 - heli, **EXACT)
    assert n["flow_margin_lpm"] == pytest.approx(200.0, **EXACT)
    assert n["head_ok"] is True and n["flow_ok"] is True
    # H5: Swamee-Jain, 3400 L/min in 100 m of 200 mm, eps 0.045 mm, nu 1e-6.
    v = (3400 / 60000) / (math.pi * 0.2 ** 2 / 4)
    re = v * 0.2 / 1e-6
    f = 0.25 / math.log10(0.045e-3 / 0.2 / 3.7 + 5.74 / re ** 0.9) ** 2
    assert data["darcy_weisbach_headloss_m"] == pytest.approx(f * (100 / 0.2) * v ** 2 / (2 * G), **EXACT)
    # H6: pump redundancy, f = 1.0 of 3400 L/min at 100 m; N = 2, then N = 3.
    p = data["pump_redundancy"]
    assert p["required_flow_lpm"] == pytest.approx(3400.0, **EXACT)
    margins = {"FP-A": 200.0, "FP-B": 0.0, "FP-C": 600.0, "FP-D": -400.0}
    for name, margin in margins.items():
        assert p["checks"][name]["flow_margin_lpm"] == pytest.approx(margin, abs=1e-9)
    assert [name for name, check in p["checks"].items() if check["qualifies"]] == ["FP-A", "FP-B", "FP-C"]
    assert p["checks"]["FP-D"]["flow_ok"] is False and p["checks"]["FP-D"]["head_ok"] is True
    # F7: "gen-1" and "Gen-1" are one generator, so FP-A and FP-C share power.
    assert p["common_mode_pairs"] == [["FP-A", "FP-C", ["power"]]]
    assert p["independent_set"] == ["FP-A", "FP-B"]
    assert p["meets_requirement_n2"] is True and p["shortfall_n2"] == 0
    assert p["meets_requirement_n3"] is False and p["shortfall_n3"] == 1
    # H7: synthetic library row deck, 6.5 L/min/m2 for 10 min over 300 m2; F8 to F10.
    lib = data["criteria_library"]
    assert lib["keys"] == ["deck", "spill"]
    assert lib["pick_rate_lpm_per_m2"] == 6.5 and lib["pick_discharge_time_min"] == 10.0
    assert lib["area_flow_lpm"] == pytest.approx(300 * 6.5, **EXACT)
    assert lib["solution_volume_l"] == pytest.approx(300 * 6.5 * 10, **EXACT)
    assert lib["duplicate_key_refused_F8"] is True
    assert lib["boolean_rate_refused_F9"] is True and lib["quoted_rate_refused_F9"] is True
    assert lib["null_notes_F10"] == ["[VERIFY AGAINST SOURCE before use in a deliverable]", ""]
    assert lib["coinciding_area_names_refused_F11"] is True

    # H8: docs/domains/fire_safety/foam-system-sizing.md §Validation (9672c404).
    base = data["workflow"]["two_hoses"]
    assert base["flow_lpm"] == 3400
    assert base["total_l"] == 3300
    assert base["injection_lpm"] == 102
    assert base["proportioner"]["utilization_percent"] == 85
    assert base["hydraulics"]["required_pump_head_m"] == pytest.approx(99.61, abs=0.005)
    assert base["hydraulics"]["pump_head_margin_m"] == pytest.approx(20.39, abs=0.005)

    # H9: four hoses add 800 L/min to both the demand and the HOSE branch.
    high = data["workflow"]["four_hoses"]
    assert high["flow_lpm"] == 2600 + 4 * 400
    assert high["total_l"] == (39000 + 1600 * 20) * 0.03 * 2
    assert high["injection_lpm"] == 126
    assert high["proportioner"]["utilization_percent"] == 105
    assert high["hydraulics"]["required_pump_head_m"] == pytest.approx(100.509, abs=0.0005)
    for case, flow, hose_flow, meets_flow in [(base, 3400, 800, True), (high, 4200, 1600, False)]:
        prop, hyd, rows = case["proportioner"], case["hydraulics"], case["csv"]
        assert prop["solution_flow_ok"] is meets_flow and prop["ok"] is meets_flow
        assert prop["concentrate_flow_ok"] is True and prop["concentration_match_ok"] is True
        assert hyd["pump_flow_ok"] is meets_flow and hyd["pump_head_ok"] is True
        assert hyd["total_flow_lpm"] == flow
        assert hyd["pump_flow_margin_lpm"] == 3600 - flow
        assert hyd["governing_terminal"] == "HELIDECK"
        assert rows["demand_flow_lpm"] == {"helideck": 1950, "drill floor": 2600, "hoses": hose_flow}
        assert rows["citations"] == ["SYNTHETIC (H) Table 3.1 — assumed"] * 3
        assert rows["run_flow_lpm"] == {"J1": flow, "HELIDECK": 1950, "HOSE": flow - 1950}
        trunk = hazen_williams(flow, 100, 200)
        # NIST SP 811 (2008), Appendix B.8: bar to Pa and standard gravity.
        heads = {"HELIDECK": trunk + hw["HELIDECK"] + 25 + 700 / G,
                 "HOSE": trunk + hazen_williams(flow - 1950, 60, 100) + 10 + 500 / G}
        assert rows["terminal_head_m"] == pytest.approx(heads, **EXACT)
        assert hyd["required_pump_head_m"] == pytest.approx(max(heads.values()), **EXACT)
        assert hyd["pump_head_margin_m"] == pytest.approx(120 - max(heads.values()), **EXACT)


def test_routed_shortfall_cannot_read_as_a_pass(tmp_path):
    data = builder().calculate(tmp_path / "calc")
    data["workflow"]["four_hoses"]["hydraulics"]["pump_flow_ok"] = True
    with pytest.raises(AssertionError):
        assert_hand_values(data)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_h6_extra_space_does_not_create_a_third_generator(tmp_path):
    module = builder()
    module.INPUTS["pump_redundancy"]["systems"][2][3] = "Gen- 1"
    assert_hand_values(module.calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_h4_hose_loss_and_head_match_table_on_rebuild(tmp_path):
    builder().build(tmp_path / "scratch", tmp_path / "out")
    page = (tmp_path / "out/index.html").read_text(encoding="utf-8")
    h4 = page.split("<p>[H4]", 1)[1].split("</p>", 1)[0]
    trunk = hazen_williams(3400, 100, 200)
    branch = hazen_williams(1450, 60, 100)
    pressure = 500 / G
    head = trunk + branch + 10 + pressure
    assert f"<td>Head loss J1 → HOSE</td><td>{branch:.3f}</td><td>m</td>" in page
    assert f"<td>Required pump head (HOSE)</td><td>{head:.3f}</td><td>m</td>" in page
    assert f"and {branch:.3f} m" in h4
    assert f"HOSE: {trunk:.3f} + {branch:.3f} + 10 + {pressure:.3f} = {head:.3f} m" in h4


def test_h4_both_occurrences_follow_the_run_result():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for loss in (np.int32(0), np.uint64(7), 6.78251):
        data["network"]["runs"]["HOSE"]["headloss_m"] = loss
        sections = module.sections(data)
        h4 = sections[4].split("<p>[H4]", 1)[1].split("</p>", 1)[0]
        assert f"and {loss:.3f} m" in h4
        assert f" + {loss:.3f} + 10" in h4
        assert f"<td>Head loss J1 → HOSE</td><td>{loss:.3f}</td>" in sections[6]


def test_h4_refuses_invalid_or_missing_run_losses():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    runs = data["network"]["runs"]
    for run in runs.values():
        original = run["headloss_m"]
        for bad in (math.nan, math.inf, -math.inf, -1, None, True, np.bool_(False),
                    np.ma.masked, np.ma.array(1, mask=True), timedelta(days=1),
                    datetime(2026, 1, 1), np.timedelta64(1, "D"), np.datetime64("2026-01-01"),
                    1 + 0j, "6.782", "bad"):
            run["headloss_m"] = bad
            with pytest.raises((TypeError, ValueError), match="headloss_m"):
                module.sections(data)
        run["headloss_m"] = original
    for run in runs.values():
        del run["headloss_m"]
    with pytest.raises((TypeError, ValueError), match="headloss_m"):
        module.sections(data)


def test_report_refuses_invalid_head_and_signed_margin():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for row, key in [(data["network"]["terminals"]["HOSE"], "required_pump_head_m"),
                     (data["workflow"]["four_hoses"]["hydraulics"], "pump_flow_margin_lpm")]:
        original = row[key]
        for bad in (math.nan, True, np.timedelta64(1, "s"), np.ma.masked, "bad"):
            row[key] = bad
            with pytest.raises((TypeError, ValueError)):
                module.sections(data)
        row[key] = original


def test_f1_distinguishes_discharge_time_from_flow():
    from digitalmodel.foam_system.sizing import Citation, FoamCriterion

    page = (REPORT / "index.html").read_text(encoding="utf-8")
    f1 = page.split("<p>F1 (fixed).", 1)[1].split("</p>", 1)[0]
    assert f"With a NaN discharge time, demand stayed at {300 * 6.5:.0f} L/min" in f1
    assert "solution volume and total concentrate were NaN" in f1
    assert "<code>FoamCriterion</code> now rejects non-finite discharge times" in f1
    with pytest.raises(ValueError, match="discharge_time_min"):
        FoamCriterion("deck", 6.5, math.nan, Citation("SYNTHETIC", "example", "none"))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["concentrate"]["total_l"] = 1650.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_in_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_the_bound_source_bytes():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    try:
        module.kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as error:
        pytest.skip(str(error))


def test_report_includes_turbulent_boundary():
    assert "turbulent for Re ≥ 4000" in (REPORT / "index.html").read_text(encoding="utf-8")


def test_h4_correction_follows_main_revision_m():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    dates = [entry["date"] for entry in changes]
    assert dates == sorted(dates)
    last_two = [(entry["revision"], entry["date"]) for entry in changes[-2:]]
    assert last_two == [("M", "2027-01-02"), ("N", "2027-01-02")]
    assert changes[-2]["change"].startswith("Binds the report to main commit 7d4f22b0 (#8673)")
    assert changes[-1]["change"].startswith("Corrects the J1 → HOSE loss in both parts of H4")


def test_darcy_revision_preserves_foam_report_history():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    letters = [entry["revision"] for entry in changes]
    assert letters == sorted(set(letters))
    assert letters[7:11] == ["H", "I", "J", "K"]
    by_letter = {entry["revision"]: entry["change"] for entry in changes}
    assert by_letter["H"].startswith("Binds the report to main commit d2d91cec (#8824)")
    assert by_letter["I"].startswith("Fixes F11")
    assert by_letter["J"].startswith("FIX 081 applies the monitor minimum")
    assert by_letter["K"].startswith("Corrects both Darcy regime boundaries")

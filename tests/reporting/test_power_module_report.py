# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7106)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_power_module_report.py"
REPORT = ROOT / "docs/reports/modules/power"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("power_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_sharing(load_kw):
    """A 1000 kW at 4 %, B 500 kW at 5 %, 60 Hz; returns (frequency or None, P_A, P_B, unserved)."""
    if load_kw <= 1400.0:  # both on their slopes: sum P = 35,000 df / 60
        df = load_kw * 60.0 / 35_000.0
        return 60.0 - df, 25_000.0 * df / 60.0, 10_000.0 * df / 60.0, 0.0
    if load_kw < 1500.0:  # A at rating, B takes the rest: P_B = 10,000 df / 60
        df = (load_kw - 1000.0) * 60.0 / 10_000.0
        return 60.0 - df, 1000.0, load_kw - 1000.0, 0.0
    return None, 1000.0, 500.0, load_kw - 1500.0  # frequency not unique at or below 57 Hz


def assert_row(row, load_kw):
    f, pa, pb, unserved = hand_sharing(load_kw)
    a, b = (o["power_kw"] for o in row["gen_outputs"])
    assert [o["gen_id"] for o in row["gen_outputs"]] == ["a", "b"]
    assert [o["pct_rated"] for o in row["gen_outputs"]] == pytest.approx(
        [pa / 10, pb / 5], abs=0.002
    )
    assert a == pytest.approx(pa, abs=0.01)
    assert b == pytest.approx(pb, abs=0.01)
    assert a + b + row["unserved_kw"] == pytest.approx(load_kw, abs=0.01)
    assert row["unserved_kw"] == pytest.approx(unserved, abs=1e-9)
    if f is not None:
        assert row["frequency_hz"] == pytest.approx(f, abs=1e-4)
    else:
        assert 0 <= row["frequency_hz"] <= 57.0 + 1e-4


def assert_oracle(data):
    w = data["worked"]
    assert w["curve_a_kw"] == pytest.approx(1000.0 * 1.0 / (60.0 * 0.04), rel=1e-12)
    assert w["reactive_kvar"] == pytest.approx(600.0 * 9.6 / (480.0 * 0.04), rel=1e-12)
    assert_row(w["droop_only"], 900.0)
    assert w["droop_only"]["frequency_hz"] == pytest.approx(58.4571, abs=1e-4)
    iso = w["isochronous_a"]
    assert iso["frequency_hz"] == 60.0
    assert [o["power_kw"] for o in iso["gen_outputs"]] == pytest.approx([900.0, 0.0], abs=1e-12)
    assert iso["unserved_kw"] == 0
    assert [o["pct_rated"] for o in iso["gen_outputs"]] == [90, 0]
    assert w["recommended_droop_pct"] == pytest.approx([4.0, 6.0], rel=1e-12)
    assert w["f2_zero_droop"].startswith("ValueError")
    assert data["inputs"]["load_sweep_kw"] == [300, 600, 900, 1200, 1400, 1450, 1500, 1800]
    for load, row in zip(data["inputs"]["load_sweep_kw"], data["load_sweep"], strict=True):
        assert_row(row, load)
    assert_load_flow_oracle(data["load_flow"])
    assert_bess_oracle(data["bess"])


def hand_bess_limits(soc):
    """100 kWh, 50 kW, SOC 0.10 to 0.90, 0.05 derating band, 0.20 island reserve:
    (discharge, island discharge, charge) [kW]."""
    def derate(margin):
        return 0.0 if margin <= 0 else 50.0 * min(1.0, margin / 0.05)
    return derate(soc - 0.10), derate(soc - 0.30), derate(0.90 - soc)


def assert_bess_oracle(b):
    assert b["inputs"]["soc_sweep"] == [0.1, 0.12, 0.15, 0.3, 0.32, 0.35, 0.5, 0.85, 0.87, 0.9]
    for row in b["soc_sweep"]:
        hand = hand_bess_limits(row["soc"])
        got = (row["max_discharge_kw"], row["max_discharge_island_kw"], row["max_charge_kw"])
        assert got == pytest.approx(hand, abs=1e-9), row["soc"]
    w = b["worked"]
    assert w["setpoint_kw"] == 50.0  # 80 kW asked, clamped to the 50 kW rating
    assert w["soc_after"] == pytest.approx(0.5 - 50.0 * 0.5 / 100.0, abs=1e-12)  # 0.25
    assert w["island_discharge_after_kw"] == 0.0  # 0.25 is below the 0.30 island floor
    assert w["discharge_after_kw"] == 50.0
    assert w["charge_request_kw"] == pytest.approx(-30.0, abs=1e-9)  # at SOC 0.87
    # F13: 50 kW for 2 h asks 100 kWh; 40 kWh lie above soc_min; SOC is clamped.
    assert w["f13_soc_after"] == 0.1
    assert w["f13_energy_asked_kwh"] == 100.0 and w["f13_energy_available_kwh"] == pytest.approx(40.0)
    assert w["f13_energy_delivered_kwh"] == pytest.approx(40.0, abs=1e-9)  # F13 fixed: 40 of 100 kWh
    for key in ("f11_nan_soc", "f11_zero_capacity", "f12_nan_request", "f12_negative_dt"):
        assert b[key].startswith("ValueError"), key


def test_wrong_bess_value_fails_oracle():
    data = builder().calculate()
    data["bess"]["soc_sweep"][1]["max_discharge_kw"] += 1.0
    with pytest.raises(AssertionError):
        assert_bess_oracle(data["bess"])


def hand_two_bus(p):
    """Lossless 1 pu slack, x = 0.1 pu, unity-pf load p: (V2, angle2 [deg], Q1), high-voltage root."""
    c = (1.0 - (p / 5.0) ** 2) ** 0.5
    return ((1.0 + c) / 2.0) ** 0.5, -math.degrees(0.5 * math.asin(p / 5.0)), 5.0 * (1.0 - c)


def assert_load_flow_oracle(lf):
    assert lf["inputs"]["p_load_pu"] == [1.0, 2.0, 3.0, 4.0, 4.9, 5.5]
    cases = {c["p_load_pu"]: c for c in lf["cases"]}
    # The solver stops at a 1e-6 pu mismatch; 1e-5 bounds the state error here.
    for p in (1.0, 2.0, 3.0, 4.0, 4.9):
        c = cases[p]
        assert c["converged"] is True
        v2, angle2, q1 = hand_two_bus(p)
        b1, b2 = c["bus_results"]
        assert b1["v_pu"] == 1.0 and b1["angle_deg"] == 0.0
        assert b2["v_pu"] == pytest.approx(v2, abs=1e-5)
        assert b2["angle_deg"] == pytest.approx(angle2, abs=1e-5)
        assert b1["p_net_pu"] == pytest.approx(p, abs=1e-5)
        assert b1["q_net_pu"] == pytest.approx(q1, abs=1e-5)
        (br,) = c["branch_results"]
        assert br["p_loss_pu"] == pytest.approx(0.0, abs=1e-9)
        assert br["q_loss_pu"] == pytest.approx(q1, abs=1e-5)
    # Closed-form spot values of section 5.
    assert hand_two_bus(3.0)[0] == pytest.approx(0.9 ** 0.5, rel=1e-12)
    assert hand_two_bus(4.0)[2] == pytest.approx(2.0, rel=1e-12)
    assert cases[5.5] == {"p_load_pu": 5.5, "converged": False, "iterations": 50}
    assert lf["f8_unknown_bus"].startswith("ValueError") and "bus 9" in lf["f8_unknown_bus"]
    assert lf["f8_self_loop"].startswith("ValueError") and "same bus" in lf["f8_self_loop"]
    assert lf["f9_nan_tap"].startswith("ValueError") and "finite" in lf["f9_nan_tap"]


def test_wrong_load_flow_value_fails_oracle():
    data = builder().calculate()
    data["load_flow"]["cases"][2]["bus_results"][1]["v_pu"] += 1e-3
    with pytest.raises(AssertionError):
        assert_load_flow_oracle(data["load_flow"])


def assert_fault_oracle(case):
    # H17, IAEI July/August 2018 example: 1500 kVA, 5.75 %, 480 V on 13.2 kV, 6740 A.
    rt3 = 3 ** 0.5
    fla = 1500e3 / (rt3 * 480.0)
    kva_sc = rt3 * 13200.0 * 6740.0 / 1000.0
    zs = 100.0 * 1500.0 / kva_sc
    w, b = case["with_source"], case["infinite_bus"]
    assert w["full_load_current_a"] == pytest.approx(fla, rel=1e-12)
    assert w["short_circuit_kva"] == pytest.approx(kva_sc, rel=1e-12)
    assert w["source_percent_impedance"] == pytest.approx(zs, rel=1e-12)
    assert w["fault_current_a"] == pytest.approx(100.0 * fla / (5.75 + zs), rel=1e-12)
    assert b["fault_current_a"] == pytest.approx(100.0 * fla / 5.75, rel=1e-12)
    assert b["source_percent_impedance"] is None and b["short_circuit_kva"] is None
    assert w["rating_margin_a"] == pytest.approx(30000.0 - 100.0 * fla / (5.75 + zs), rel=1e-12)
    # FIX 028: 30,000 A lies between the estimate and the infinite-bus bound, so unresolved.
    assert b["fault_current_a"] > 30000.0 > w["fault_current_a"]
    assert w["rating_satisfied"] is None and w["x_over_r"] is None
    # Published values, from the article's rounded intermediates (0.97 %, 1,804 A).
    assert w["fault_current_a"] == pytest.approx(26845.0, rel=1e-3)
    assert b["fault_current_a"] == pytest.approx(31374.0, rel=1e-3)


def test_fault_oracle_on_committed_and_replayed_results():
    assert_fault_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["fault"])
    assert_fault_oracle(builder().calculate()["fault"])


def test_table_9_uses_h17_source_power():
    kva = 3 ** 0.5 * 13_200 * 6740 / 1000
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"100 × 1500 / {kva:,.1f} [H17]" in page


def test_wrong_fault_value_fails_oracle():
    case = builder().calculate()["fault"]
    case["with_source"]["fault_current_a"] = case["infinite_bus"]["fault_current_a"]  # source left out
    with pytest.raises(AssertionError):
        assert_fault_oracle(case)


def assert_island_oracle(il):
    """H18: least-squares ROCOF and the wrapped vector shift, by hand (revision L)."""
    t, f = il["inputs"]["timestamps_s"], il["inputs"]["frequencies_hz"]
    tm, fm = sum(t) / len(t), sum(f) / len(f)
    slope = sum((a - tm) * (b - fm) for a, b in zip(t, f, strict=True)) / sum((a - tm) ** 2 for a in t)
    assert slope == pytest.approx(-0.95, rel=1e-9)
    assert il["rocof_hz_per_s"] == pytest.approx(slope, rel=1e-9)
    assert il["vector_shift_deg"] == pytest.approx(20.0, abs=1e-12)
    assert il["rocof_tripped"] is False and il["vector_shift_tripped"] is True and il["tripped"] is True
    assert il["f15_unequal_lengths"].startswith("ValueError: timestamps and frequencies must have the same length")
    for key in ("f16_nan_frequency", "f16_equal_times", "f16_nan_angle"):
        assert il[key].startswith("ValueError: "), key


def test_island_oracle_on_committed_and_replayed_results():
    assert_island_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["island"])
    assert_island_oracle(builder().calculate()["island"])


def test_wrong_island_value_fails_oracle():
    case = builder().calculate()["island"]
    case["vector_shift_deg"] = 340.0  # the unwrapped angle
    with pytest.raises(AssertionError):
        assert_island_oracle(case)


def assert_grading_oracle(gr):
    """H19: very-inverse grading by hand on the module's equation (revision M)."""
    t_down = 19.61 / (10.0**2 - 1.0) + 0.491
    t_up = 2.0 * (19.61 / (5.0**2 - 1.0) + 0.491)
    assert t_down == pytest.approx(0.689080808, rel=1e-9)
    assert gr["downstream_time_s"] == pytest.approx(t_down, rel=1e-9)
    assert gr["upstream_time_s"] == pytest.approx(t_up, rel=1e-9)
    assert gr["margin_s"] == pytest.approx(t_up - t_down, rel=1e-9)
    assert gr["pass"] is True
    assert gr["f17_negative_margin"].startswith("ValueError: min_margin_s must not be negative")
    for key in ("f17_nan_margin", "f18_nan_minimum_operate", "f18_negative_restraint",
                "f18_zero_instantaneous"):
        assert gr[key].startswith("ValueError: "), key


def test_grading_oracle_on_committed_and_replayed_results():
    assert_grading_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["grading"])
    assert_grading_oracle(builder().calculate()["grading"])


def test_wrong_grading_value_fails_oracle():
    case = builder().calculate()["grading"]
    case["margin_s"] = -case["margin_s"]  # downstream minus upstream
    with pytest.raises(AssertionError):
        assert_grading_oracle(case)


def assert_arc_oracle(af):
    """H20: Ralph Lee (1982) incident energy and boundary by hand (revision O)."""
    numerator = 2.142e6 * 34.5 * 20.0 * 0.1
    energy = numerator / 914.4**2
    assert energy == pytest.approx(176.765, rel=1e-5)
    assert af["lee"]["incident_energy_j_per_cm2"] == pytest.approx(energy, rel=1e-12)
    assert af["lee"]["incident_energy_cal_per_cm2"] == pytest.approx(energy / 4.184, rel=1e-12)
    assert af["lee"]["arc_flash_boundary_mm"] == pytest.approx((numerator / (1.2 * 4.184)) ** 0.5, rel=1e-12)
    assert af["lee"]["within_ieee_1584_voltage_range"] is False
    # Inshaw and Wilson (2004) eq (9), cal/cm2 constant 5.12e5: agreement to 1e-4.
    published = 5.12e5 * 34.5 * 20.0 * 0.1 / 914.4**2
    assert af["lee"]["incident_energy_cal_per_cm2"] == pytest.approx(published, rel=1e-4)
    # The dispatcher above 15 kV returns the same Lee value with no arcing current.
    assert af["dispatcher_voa"]["incident_energy_j_per_cm2"] == pytest.approx(energy, rel=1e-12)
    assert af["dispatcher_voa"]["arcing_current_ka"] is None
    # F19: the Lee interface takes 100 mm (energy scales with 1/D^2); the dispatcher refuses it.
    assert af["f19_lee_100_mm_j_per_cm2"] == pytest.approx(energy * (914.4 / 100.0) ** 2, rel=1e-12)
    assert af["f19_dispatcher_100_mm"].startswith("ValueError: working_distance_mm must be at least 305 mm")


def test_arc_oracle_on_committed_and_replayed_results():
    assert_arc_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["arc_flash"])
    assert_arc_oracle(builder().calculate()["arc_flash"])


def test_wrong_arc_value_fails_oracle():
    case = builder().calculate()["arc_flash"]
    case["lee"]["incident_energy_j_per_cm2"] *= 914.4 / 1000.0  # distance read in m x 1000 as 1000 mm once
    with pytest.raises(AssertionError):
        assert_arc_oracle(case)


def assert_commissioning_oracle(cm):
    """H21: commissioning sequence and resistance criterion by hand (revision P)."""
    assert cm["fat_step_ids"] == [f"FAT-{k:03d}" for k in range(1, 7)]
    # Each template step depends on the one before; the subsystem step on the last template step.
    assert cm["fat_dependencies"] == [[]] + [[f"FAT-{k:03d}"] for k in range(1, 6)]
    assert cm["fat_001_criterion"] == "R >= 100 MOhm"
    # 0.1 GOhm = 1e8 ohm, equal to the 100 MOhm limit; the limit is inclusive, so the pass stands.
    assert cm["at_limit"] == {"passed": 1, "failed": 0, "not_run": 5, "errors": []}
    # 99.9 MOhm misses the limit, so a stated pass is judged a fail with a critical punch item.
    assert cm["below_limit"] == {"passed": 0, "failed": 1, "not_run": 5, "errors": []}
    assert cm["below_limit_punch"] == [
        "FAT-001 critical: Insulation resistance test: 99.9 MOhm (criterion: R >= 100 MOhm)"]
    assert cm["f20_duplicate"] == "ValueError: duplicate result for FAT-001"


def test_commissioning_oracle_on_committed_and_replayed_results():
    assert_commissioning_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["commissioning"])
    assert_commissioning_oracle(builder().calculate()["commissioning"])


def test_wrong_commissioning_value_fails_oracle():
    case = builder().calculate()["commissioning"]
    case["at_limit"] = {"passed": 0, "failed": 1, "not_run": 5, "errors": []}  # an exclusive limit
    with pytest.raises(AssertionError):
        assert_commissioning_oracle(case)


def test_f20_counted_once_fails_oracle():
    case = builder().calculate()["commissioning"]
    case["f20_duplicate"] = {"passed": 0, "failed": 1, "not_run": 5, "errors": []}  # a retest replacing the pass
    with pytest.raises(AssertionError):
        assert_commissioning_oracle(case)


def assert_ems_oracle(em):
    """H22: merit-order dispatch and one islanded cycle by hand; F21 and F22 (revision Q)."""
    # Order (priority, cost): pv (1, 0), bess (1, 0.05), diesel (2, 0.25). SOC 0.32, floor 0.10.
    assert em["grid_dispatch_kw"] == {"pv": 300.0, "bess": 50.0, "diesel": 250.0}
    # Island floor 0.10 + 0.20 = 0.30, margin 0.02: 50 x 0.02 / 0.05 = 20 kW; diesel 600 - 320.
    isl = em["island_dispatch_kw"]
    assert isl["pv"] == 300.0
    assert isl["bess"] == pytest.approx(50.0 * 0.02 / 0.05, rel=1e-12)
    assert isl["diesel"] == pytest.approx(600.0 - 300.0 - 20.0, rel=1e-12)
    # H18 record trips; 900 kW against 300 + 20 + 400 = 720 kW leaves 180 kW unserved.
    up = em["island_update"]
    assert up["mode"] == "islanded" and up["frequency_hz"] == 59.7 and up["grid_import_kw"] == 0.0
    assert up["generation_kw"] == pytest.approx(720.0, rel=1e-12)
    assert up["unserved_kw"] == pytest.approx(180.0, rel=1e-12)
    assert em["f21_nan_load"] == em["f21_negative_load"] == "ValueError: load_kw must be finite and >= 0"
    assert em["f21_boolean_load"] == "ValueError: load_kw must be a real number"
    # F22: min(600 - 300 remaining, 50 controller, 30 asset) = 30 kW.
    assert em["inputs"]["f22_bess_asset_kw"] == 30.0 and em["f22_bess_dispatch_kw"] == 30.0


def test_ems_oracle_on_committed_and_replayed_results():
    assert_ems_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["ems"])
    assert_ems_oracle(builder().calculate()["ems"])


def test_wrong_ems_value_fails_oracle():
    case = builder().calculate()["ems"]
    case["island_dispatch_kw"]["bess"] = 50.0  # the island reserve ignored
    with pytest.raises(AssertionError):
        assert_ems_oracle(case)


def test_revision_g_mixed_load_threshold():
    # The shifted line gives 1000 * (61.5 - 60) / (60 * 0.05) = 500 kW.
    from digitalmodel.power.microgrid.droop_control import GovernorDroop, power_at_frequency

    nominal = power_at_frequency(GovernorDroop(1000, 5, no_load_freq_hz=61.5), 60)
    assert nominal == pytest.approx(500)
    threshold = 1000 + nominal
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    change = next(c["change"] for c in changes if c["revision"] == "G")
    assert f"only demand above {threshold:g} kW" in change
    assert f"{1600 - threshold:g} kW unserved at 1600 kW" in change


def test_report_records_revision_q():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    q = next(c for c in changes if c["revision"] == "Q")
    assert "F21" in q["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F21, fixed in revision Q.</b>" in text and "<b>F22, fixed in revision U.</b>" in text
    assert "[H22]" in text and "Table 5f." in text
    assert "Revision Q reviews" in (REPORT / "README.md").read_text(encoding="utf-8")


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["load_sweep"][-2]["gen_outputs"][1]["power_kw"] -= 7.55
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
    assert "<b>F13, fixed in revision E.</b>" in text and "<b>F13, open.</b>" not in text
    assert "<b>F10, fixed in revisions F and K.</b>" in text
    assert "F10, fixed in revision F except PV reactive limits" not in text
    assert "<b>F7, fixed in revisions G and H.</b>" in text and "57.9 Hz" in text
    assert "<b>F10, open.</b>" not in text
    assert "<b>F19, open.</b>" in text and "H20" in text
    assert "<b>F14, fixed in revision J.</b>" in text and "<b>F14, open.</b>" not in text and "IAEI Magazine" in text


def test_f10_load_flow_flags_low_voltage_and_drops_non_converged_values():
    lf = builder().calculate()["load_flow"]
    low = lf["f10_low_voltage"]
    # Closed form at 3 pu: V2 = 0.9**0.5 = 0.948683 pu, below the 0.95 pu floor.
    assert low["v_pu"] == pytest.approx(0.9 ** 0.5, abs=1e-5)
    assert low["v_status"] == "low" and low["voltage_violations"] == [2]
    past = lf["f10_not_converged"]
    assert past["converged"] is False
    assert past["bus_results"] == [] and past["branch_results"] == []


def test_sweep_covers_the_single_unsaturated_machine():
    data = builder().calculate()
    i = data["inputs"]["load_sweep_kw"].index(1450)
    assert_row(data["load_sweep"][i], 1450)


def test_oracle_rejects_wrong_utilisation():
    data = builder().calculate()
    data["load_sweep"][0]["gen_outputs"][0]["pct_rated"] = 100
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_report_distinguishes_nan_and_infinity():
    page = builder().render(builder().calculate())
    assert "infinite unserved load" in page
    assert "F5, fixed" in page and "F6, fixed" in page


def test_zero_droop_replay_uses_two_1000_kw_units(monkeypatch):
    from digitalmodel.power.microgrid import droop_control as dc

    solve = dc.parallel_load_sharing
    cases = []

    def record(units, load, *args):
        if units[0].governor.droop_percent == 0:
            cases.append((load, [g.governor.rated_power_kw for g in units]))
        return solve(units, load, *args)

    monkeypatch.setattr(dc, "parallel_load_sharing", record)
    builder().calculate()
    assert cases == [(1500, [1000, 1000])]


def test_f10_pv_bus_past_q_max_is_held_at_the_limit():
    held = builder().calculate()["load_flow"]["f10_q_limit"]
    # By hand: 10 V2 (V2 - 1) = 0.3 - 0.5, so V2 = (1 + 0.92**0.5) / 2 = 0.979583 pu.
    v2 = (1.0 + 0.92 ** 0.5) / 2.0
    assert held["v_pu"] == pytest.approx(v2, abs=1e-9)
    assert held["q_gen_pu"] == pytest.approx(0.3, abs=1e-9)
    assert held["q_limit"] == "max"
    assert held["slack_q_pu"] == pytest.approx(10.0 * (1.0 - v2), abs=1e-9)
    assert held["q_limited_buses"] == [2]


def assert_goose_oracle(go):
    """H23: SCL structure and binding cases by hand; F23 and F24 (revision R)."""
    ref = "IED1/LLN0$DS_GOOSE1"
    gc = go["scl_goose_control"]
    # hex(1) == "0x1"; times and references pass through unchanged.
    assert gc == {"cbRef": "IED1/LLN0$GO$gcb01", "appID": "0x1", "confRev": 1, "datSet": ref,
                  "maxTime": 1000, "minTime": 4}
    assert go["scl_fcda"] == [{"daName": "stVal", "daType": "BOOLEAN"},
                              {"daName": "q", "daType": "QUALITY"}]
    assert go["bind_carried"] == {"pass": True, "issues": []}
    missing = f"input 'mag' is not an attribute of dataset '{ref}'"
    assert go["bind_missing"] == {"pass": False, "issues": [missing]}
    issues = go["bind_app_id_and_missing"]["issues"]
    assert len(issues) == 3 and issues[0].startswith("app_id mismatch")
    assert issues[1:] == [missing, f"input 't' is not an attribute of dataset '{ref}'"]
    assert go["app_id_above_range"] == "ValueError: app_id must be an integer in range 0x0000–0x3FFF"
    # F23 (open): retransmission times are not checked.
    assert go["f23_min_above_max"] == go["f23_zero_min"] == "accepted"


def test_goose_oracle_on_committed_and_replayed_results():
    assert_goose_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["goose"])
    assert_goose_oracle(builder().calculate()["goose"])


def test_f24_unchecked_input_fails_oracle():
    case = builder().calculate()["goose"]
    case["bind_missing"] = {"pass": True, "issues": []}  # the unfixed binding check
    with pytest.raises(AssertionError):
        assert_goose_oracle(case)


def test_report_records_revision_r():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    r = next(c for c in changes if c["revision"] == "R")
    assert "F24" in r["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F24, fixed in revision R.</b>" in text and "<b>F23, open.</b>" in text
    assert "[H23]" in text and "Table 5g." in text
    assert "Revision R reviews" in (REPORT / "README.md").read_text(encoding="utf-8")


def assert_datacenter_oracle(dc):
    """H24: path capacity by hand, SPOF cases and local levels; F25 (revision S)."""
    # 0.5 x 0.75 x 0.8 = 0.3; minimum rating 100 kVA; 100 x 0.3 = 30 kVA.
    assert dc["cascaded_efficiency"] == pytest.approx(0.3, rel=1e-12)
    assert dc["bottleneck_kva"] == 100.0
    assert dc["effective_capacity_kva"] == pytest.approx(30.0, rel=1e-12)
    assert dc["spofs_independent"] == []
    assert dc["spofs_shared"] == ["switchgear"]
    # F25: a breaker listed twice in path A only is not shared with path B.
    assert dc["f25_spofs_repeated_in_one_path"] == []
    # Two paths, STS on both and no SPOF: local 3; shared switchgear leaves UPS only: 2.
    assert (dc["tier_independent"], dc["tier_shared"], dc["tier_empty"]) == (3, 2, 1)


def test_datacenter_oracle_on_committed_and_replayed_results():
    assert_datacenter_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["datacenter"])
    assert_datacenter_oracle(builder().calculate()["datacenter"])


def test_f25_repeated_listing_fails_oracle():
    case = builder().calculate()["datacenter"]
    case["f25_spofs_repeated_in_one_path"] = ["breaker"]  # the unfixed count
    with pytest.raises(AssertionError):
        assert_datacenter_oracle(case)


def test_report_records_revision_s():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_s,) = [c for c in changes if c["revision"] == "S"]
    assert "F25" in rev_s["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F25, fixed in revision S.</b>" in text
    assert "[H24]" in text and "Table 5h." in text
    assert "Revision S reviews" in (REPORT / "README.md").read_text(encoding="utf-8")


def assert_capacity_oracle(cp):
    """H25: N+1 screen and the capacity-outage table of three units by hand (revision T)."""
    # Four 500 kW modules derated 0.8: 400 kW each, 1600 kW; one lost leaves 1200 kW.
    at, over = cp["screen_at_limit"], cp["screen_over_limit"]
    assert at["usable_kw"] == pytest.approx(4 * 500 * 0.8, rel=1e-12)
    assert at["path_load_kw"] == pytest.approx([300.0] * 4, rel=1e-12)
    assert at["worst_single_failure"]["remaining_kw"] == pytest.approx(1200.0, rel=1e-12)
    assert at["worst_single_failure"]["shortfall_kw"] == 0.0
    assert at["concurrently_maintainable"] is True and at["fault_tolerant"] is False
    assert over["worst_single_failure"]["shortfall_kw"] == pytest.approx(1300.0 - 1200.0, rel=1e-12)
    assert over["concurrently_maintainable"] is False
    # Three 500 kW units, q = 0.02, binomial: P(k out) = C(3, k) q^k (1 - q)^(3 - k).
    q = 0.02
    expected = [(0.0, (1 - q) ** 3), (500.0, 3 * q * (1 - q) ** 2), (1000.0, 3 * q**2 * (1 - q)), (1500.0, q**3)]
    av = cp["availability"]
    rows = av["capacity_outage_table"]
    assert [r["capacity_out"] for r in rows] == [c for c, _ in expected]
    for row, (_, prob) in zip(rows, expected):
        assert row["probability"] == pytest.approx(prob, rel=1e-12)
    # 900 kW is carried with one unit out (1000 kW left), not with two out (500 kW).
    lolp = 3 * q**2 * (1 - q) + q**3
    assert lolp == pytest.approx(0.001184, rel=1e-12)
    assert av["loss_of_load_probability"] == pytest.approx(lolp, rel=1e-12)
    assert av["availability"] == pytest.approx(1 - lolp, rel=1e-12)
    assert av["loss_of_load_h_per_yr"] == pytest.approx(lolp * 8760.0, rel=1e-12)
    assert av["units_required_n"] == 2 and av["meets_n_plus_k"] is True


def test_capacity_oracle_on_committed_and_replayed_results():
    assert_capacity_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["critical_power"])
    assert_capacity_oracle(builder().calculate()["critical_power"])


def test_lolp_counting_one_unit_out_fails_oracle():
    case = builder().calculate()["critical_power"]
    case["availability"]["loss_of_load_probability"] = 1 - 0.98**3  # counts the one-out state as a loss
    with pytest.raises(AssertionError):
        assert_capacity_oracle(case)


def test_report_records_revision_t():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_t,) = [c for c in changes if c["revision"] == "T"]
    assert "critical_power_capacity" in rev_t["change"]
    (rev_u,) = [c for c in changes if c["revision"] == "U"]
    assert "F20" in rev_u["change"] and "F22" in rev_u["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H25]" in text and "Table 5i." in text
    assert "Revision T reviews" in (REPORT / "README.md").read_text(encoding="utf-8")


def assert_campus_oracle(ce):
    """H26: mid-year NPV, IRR and payback of a three-year flow by hand (revision V)."""
    # Flows -100, 60, 60 (USD million) at mid-year: index i is discounted by (1 + r)^(i + 0.5).
    hand_npv = -100 / 1.1**0.5 + 60 / 1.1**1.5 + 60 / 1.1**2.5
    assert hand_npv == pytest.approx(3.939928, abs=5e-7)
    assert ce["npv_10pct_mm"] == pytest.approx(hand_npv, rel=1e-12)
    # The half-year factor cancels at the root: 60 x^2 + 60 x - 100 = 0 with x = 1 / (1 + r).
    x = (-60 + math.sqrt(60**2 + 4 * 60 * 100)) / (2 * 60)
    assert 1 / x - 1 == pytest.approx(0.130662, abs=5e-7)
    assert ce["irr"] == pytest.approx(1 / x - 1, rel=1e-9)
    # Cumulative -100, -40, +20: positive 40 / 60 of the way through index 2.
    assert ce["payback_years"] == pytest.approx(2 + 40 / 60, rel=1e-12)
    # A late negative year that takes the total below zero again cancels the payback.
    assert ce["payback_years_late_loss"] is None
    # F26 (open): cumulative 10, 5, 25 is never negative, yet the module gives None, not 0.
    assert ce["f26_payback_never_negative"] is None


def test_campus_oracle_on_committed_and_replayed_results():
    assert_campus_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["campus_economics"])
    assert_campus_oracle(builder().calculate()["campus_economics"])


def test_npv_at_year_end_fails_oracle():
    case = builder().calculate()["campus_economics"]
    case["npv_10pct_mm"] = sum(f / 1.1 ** (i + 1) for i, f in enumerate([-100.0, 60.0, 60.0]))  # year-end, not mid-year
    with pytest.raises(AssertionError):
        assert_campus_oracle(case)


def test_report_records_revision_v():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_v,) = [c for c in changes if c["revision"] == "V"]
    assert "campus_economics" in rev_v["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H26]" in text and "Table 5k." in text and "<b>F26, open.</b>" in text
    assert "Revision V reviews" in (REPORT / "README.md").read_text(encoding="utf-8")


def assert_campus_flows_oracle(cf):
    """H27: yearly flows and break-even revenue of a one-block campus by hand (revision W)."""
    # 10 MW: facility 10 x 10 = 100 in index 0; IT 5 x 10 = 50 paid in index 1, the year before power (index 2).
    assert cf["facility_capex_mm"] == pytest.approx([100.0, 0.0, 0.0, 0.0], abs=1e-12)
    assert cf["it_capex_mm"] == pytest.approx([0.0, 50.0, 0.0, 0.0], abs=1e-12)
    # Revenue 4 x 10 = 40 a year over the 2-year IT life; power 10 x 1.25 x 8760 x 0.8 x 50 / 1e6 = 4.38.
    assert cf["revenue_mm"] == pytest.approx([0.0, 0.0, 40.0, 40.0], abs=1e-12)
    assert cf["power_mm"] == pytest.approx([0.0, 0.0, 4.38, 4.38], abs=1e-12)
    assert cf["other_opex_mm"] == pytest.approx([0.0, 0.0, 5.0, 5.0], abs=1e-12)
    # Deductions: 85 % at once; 15 % over 5 years, the part past index 3 taken in index 3.
    # 100: 85 + 3 | 3 | 3 | 3 + 3; 50: 42.5 + 1.5 | 1.5 | 1.5 + 1.5 + 1.5.
    deductions = [85.0 + 3.0, 42.5 + 3.0 + 1.5, 3.0 + 1.5, 6.0 + 4.5]
    assert deductions == pytest.approx([88.0, 47.0, 4.5, 10.5])
    hand_tax = [0.2 * (r - p - o - d) for r, p, o, d in zip([0, 0, 40, 40], [0, 0, 4.38, 4.38], [0, 0, 5, 5], deductions)]
    assert hand_tax == pytest.approx([-17.6, -9.4, 5.224, 4.024], abs=1e-12)
    assert cf["tax_mm"] == pytest.approx(hand_tax, abs=1e-12)
    assert cf["net_mm"] == pytest.approx([-82.4, -40.6, 25.396, 26.596], abs=1e-12)
    # Break-even: each USD million per MW a year adds 10 x (1 - 0.2) = 8 to indices 2 and 3 after tax.
    net0 = [-82.4, -40.6, -9.38 - 0.2 * (-9.38 - 4.5), -9.38 - 0.2 * (-9.38 - 10.5)]
    npv0 = sum(x / 1.1 ** (i + 0.5) for i, x in enumerate(net0))
    hand_be = -npv0 / (8 * (1.1**-2.5 + 1.1**-3.5))
    assert hand_be == pytest.approx(10.206476, abs=5e-7)
    assert cf["breakeven_revenue_10pct"] == pytest.approx(hand_be, rel=1e-9)
    assert cf["npv_at_breakeven_mm"] == pytest.approx(0.0, abs=1e-9)


def test_campus_flows_oracle_on_committed_and_replayed_results():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_campus_flows_oracle(data["campus_cash_flows"])
    assert_campus_flows_oracle(builder().calculate()["campus_cash_flows"])


def test_amortisation_tail_spread_past_the_end_fails_oracle():
    case = builder().calculate()["campus_cash_flows"]
    # Dropping the part of the 5-year amortisation past index 3, instead of taking it in index 3.
    case["tax_mm"] = [-17.6, -9.4, 5.224, 0.2 * (40 - 4.38 - 5 - 4.5)]
    with pytest.raises(AssertionError):
        assert_campus_flows_oracle(case)


def test_report_records_revision_w():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_w,) = [c for c in changes if c["revision"] == "W"]
    assert "breakeven_revenue" in rev_w["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H27]" in text and "Table 5m." in text
    assert "Revision W reviews" in (REPORT / "README.md").read_text(encoding="utf-8")


PV10 = 1.1**-2.5 + 1.1**-3.5  # mid-year factors of indices 2 and 3 at 10 %


def npv_mid_year_10pct(flows):
    """Mid-year NPV at 10 %, year 1 at index 0, written out independently of the module."""
    return sum(x / 1.1 ** (i + 0.5) for i, x in enumerate(flows))


def assert_campus_paths_oracle(cx):
    """H28: delay and later-generation paths of cash_flows and the sensitivity rows by hand (revision X)."""
    # Later generation: second IT buy of 50 in index 3, revenue 4 x 0.75 x 10 = 30 in indices 4 and 5.
    # Deductions 88, 47, 4.5, 3 + 1.5 + 42.5 + 1.5 = 48.5, 3 + 1.5 + 1.5 = 6, 1.5 + 4.5 = 6.
    g = cx["later_generation"]
    assert g["it_capex_mm"] == pytest.approx([0, 50, 0, 50, 0, 0], abs=1e-12)
    assert g["revenue_mm"] == pytest.approx([0, 0, 40, 40, 30, 30], abs=1e-12)
    ded = [88.0, 47.0, 4.5, 48.5, 6.0, 6.0]
    rev, cost = [0, 0, 40, 40, 30, 30], [0, 0, 9.38, 9.38, 9.38, 9.38]
    tax = [0.2 * (r - c - d) for r, c, d in zip(rev, cost, ded)]
    assert tax == pytest.approx([-17.6, -9.4, 5.224, -3.576, 2.924, 2.924], abs=1e-12)
    assert g["tax_mm"] == pytest.approx(tax, abs=1e-12)
    assert g["net_mm"] == pytest.approx([-82.4, -40.6, 25.396, -15.804, 17.696, 17.696], abs=1e-12)
    # Power one year late, IT waits: facility keeps index 0, IT moves to index 2, revenue to indices 3 and 4.
    d = cx["delay"]
    assert d["facility_capex_mm"] == pytest.approx([100, 0, 0, 0, 0], abs=1e-12)
    assert d["it_capex_mm"] == pytest.approx([0, 0, 50, 0, 0], abs=1e-12)
    assert d["revenue_mm"] == pytest.approx([0, 0, 0, 40, 40], abs=1e-12)
    ded = [88.0, 3.0, 47.0, 4.5, 3.0 + 4.5]
    tax = [0.2 * (r - c - dd) for r, c, dd in zip([0, 0, 0, 40, 40], [0, 0, 0, 9.38, 9.38], ded)]
    assert d["tax_mm"] == pytest.approx(tax, abs=1e-12)
    assert d["net_mm"] == pytest.approx([-82.4, 0.6, -40.6, 25.396, 25.996], abs=1e-12)
    # IT already bought: paid in index 1 as planned, earns only in index 3 (one year of two lost).
    b = cx["delay_bought"]
    assert b["it_capex_mm"] == pytest.approx([0, 50, 0, 0], abs=1e-12)
    assert b["revenue_mm"] == pytest.approx([0, 0, 0, 40], abs=1e-12)
    assert b["tax_mm"] == pytest.approx([-17.6, -9.4, -0.9, 4.024], abs=1e-12)
    assert b["net_mm"] == pytest.approx([-82.4, -40.6, 0.9, 26.596], abs=1e-12)
    # Sensitivity rows on the H27 block, NPV at 10 %.
    base = npv_mid_year_10pct([-82.4, -40.6, 25.396, 26.596])
    assert cx["base_npv_10pct_mm"] == pytest.approx(base, abs=1e-9)
    s = cx["sensitivity"]
    assert set(s) == set(cx["sensitivity_order"])
    assert cx["sensitivity_order"] == [
        "Revenue rate, 20 % lower or higher", "All capital, 20 % higher or lower", "Later contracts, 20 % lower",
        "Power price, 50 % higher or lower", "Power one year late", "Power one year late, IT already bought"]
    # Revenue 4 -> 3.2 or 4.8: 0.8 x 10 x (1 - 0.2) = 6.4 after tax in indices 2 and 3.
    rows = s["Revenue rate, 20 % lower or higher"]
    assert [r["changed"] for r in rows] == [{"revenue_mm_per_mw_year": pytest.approx(v)} for v in (3.2, 4.8)]
    assert [r["npv_10pct_mm"] for r in rows] == pytest.approx([base - 6.4 * PV10, base + 6.4 * PV10], abs=1e-9)
    # Capital x 1.2 or 0.8: capex 20 and 10 more in indices 0 and 1, deductions 20 % of 88, 47, 4.5, 10.5 more.
    delta = [-20 + 0.2 * 17.6, -10 + 0.2 * 9.4, 0.2 * 0.9, 0.2 * 2.1]
    dpv = npv_mid_year_10pct(delta)
    rows = s["All capital, 20 % higher or lower"]
    assert [r["changed"] for r in rows] == [
        {"facility_rate_mm_per_mw": pytest.approx(10 * f), "it_rate_mm_per_mw": pytest.approx(5 * f)} for f in (1.2, 0.8)]
    assert [r["npv_10pct_mm"] for r in rows] == pytest.approx([base + dpv, base - dpv], abs=1e-9)
    # Power 50 -> 75 or 25 USD/MWh: 2.19 x (1 - 0.2) = 1.752 after tax in indices 2 and 3.
    rows = s["Power price, 50 % higher or lower"]
    assert [r["npv_10pct_mm"] for r in rows] == pytest.approx([base - 1.752 * PV10, base + 1.752 * PV10], abs=1e-9)
    # F27: one generation, so a 20 % lower later-contract factor changes nothing.
    (row,) = s["Later contracts, 20 % lower"]
    assert row["changed"] == {"later_revenue_factor": pytest.approx(0.8)}
    assert row["npv_10pct_mm"] == pytest.approx(base, abs=1e-12)
    (row,) = s["Power one year late"]
    assert row["changed"] == {"delay_years": 1}
    assert row["npv_10pct_mm"] == pytest.approx(npv_mid_year_10pct([-82.4, 0.6, -40.6, 25.396, 25.996]), abs=1e-9)
    (row,) = s["Power one year late, IT already bought"]
    assert row["changed"] == {"delay_years": 1, "delay_it_already_bought": True}
    assert row["npv_10pct_mm"] == pytest.approx(npv_mid_year_10pct([-82.4, -40.6, 0.9, 26.596]), abs=1e-9)
    # F28: a valid one-year IT life makes the IT-already-bought row invalid, and sensitivity refuses.
    assert cx["f28_one_year_life"] == "ValueError: the delay must be shorter than the IT life"


def test_campus_paths_oracle_on_committed_and_replayed_results():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_campus_paths_oracle(data["campus_sensitivity"])
    assert_campus_paths_oracle(builder().calculate()["campus_sensitivity"])


def test_later_generation_at_full_rate_fails_oracle():
    case = builder().calculate()["campus_sensitivity"]
    # Ignoring later_revenue_factor: the second generation earns 40, not 30.
    case["later_generation"]["revenue_mm"] = [0, 0, 40, 40, 40, 40]
    with pytest.raises(AssertionError):
        assert_campus_paths_oracle(case)


def test_report_records_revision_x():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_x,) = [c for c in changes if c["revision"] == "X"]
    assert "sensitivity" in rev_x["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H28]" in text and "Table 5n." in text and "<b>F27, open.</b>" in text and "<b>F28, open.</b>" in text
    assert "Revision X reviews" in (REPORT / "README.md").read_text(encoding="utf-8")


def npv_mid_year(flows, rate):
    """Mid-year NPV, year 1 at index 0, written out independently of the module."""
    return sum(x / (1 + rate) ** (i + 0.5) for i, x in enumerate(flows))


def assert_campus_run_oracle(cy):
    """H29 and H30: input table, comparison cases of run and the cited table copy (revision Y)."""
    # load_inputs and base_case on the synthetic table.
    # A fresh run holds tuples where results.json holds lists.
    assert list(cy["loaded"]["facility_phasing"]) == [1.0] and list(cy["loaded"]["discount_rates"]) == [0.08, 0.1]
    b = cy["base_case"]
    assert b["it_life_years"] == 2 and list(b["block_start_years"]) == [2] and b["amortisation_years"] == 5
    assert b["later_revenue_factor"] == 1.0 and b["delay_years"] == 0 and b["delay_it_already_bought"] is False
    assert cy["main_matches_run"] is True
    assert len(cy["sensitivity_rows"]) == 6 and cy["scan_points"] == 37
    # Base: the revision W flows, in USD billion.
    assert cy["cash_flow_usd_bn"]["net"] == pytest.approx([-0.0824, -0.0406, 0.025396, 0.026596], abs=1e-12)
    for rate, key in ((0.08, "8%"), (0.10, "10%")):
        cases = {
            "base": [-82.4, -40.6, 25.396, 26.596],
            # Capital 120 and 60; deductions 105.6, 56.4, 5.4, 12.6; tax -21.12, -11.28, 7.044, 5.604.
            "late_2026_prices": [-120 + 21.12, -60 + 11.28, 50 - 9.38 - 7.044, 50 - 9.38 - 5.604],
            # Rent 150 USD/kW-month = 1.8 USD million per MW a year; 18 a year less other cost 5; deductions
            # 88, 3, 3, 6.
            "landlord": [-100 + 17.6, 0.6, 13 - 0.2 * (13 - 3), 13 - 0.2 * (13 - 6)],
            # Capital 100 in index 0; fee 30 less cost 5 in indices 1 and 2; deductions 88, 3, 9.
            "lng_terminal": [-100 + 17.6, 25 - 0.2 * (25 - 3), 25 - 0.2 * (25 - 9)],
        }
        for name, flows in cases.items():
            assert cy[name]["npv_usd_bn"][key] * 1e3 == pytest.approx(npv_mid_year(flows, rate), abs=1e-9), name
    assert npv_mid_year(cases["landlord"], 0.10) == pytest.approx(-61.068, abs=5e-4)
    assert npv_mid_year(cases["lng_terminal"], 0.10) == pytest.approx(-43.531, abs=5e-4)
    # Break-even revenue is linear: 8 R per year after tax in indices 2 and 3.
    late = npv_mid_year(cases["late_2026_prices"], 0.10)
    assert cy["late_2026_prices"]["breakeven_revenue_mm_per_mw_year"]["10%"] == pytest.approx(
        5 - late / (8 * PV10), rel=1e-9)
    assert cy["breakeven_revenue_mm_per_mw_year"]["10%"] == pytest.approx(10.206476, abs=5e-7)
    # Sum of net flows is 16 R - 135.008: a zero IRR at R = 8.438, between the scan points 8 and 8.5.
    assert cy["zero_irr_revenue"] == pytest.approx(8.438, abs=1e-12)
    assert cy["irr_at_zero_irr_revenue"] == pytest.approx(0.0, abs=1e-9)
    assert cy["irr_by_revenue"]["8"] < 0 < cy["irr_by_revenue"]["8.5"]
    # F29: a bad input is refused by name.
    assert cy["f29"] == {"list_it_mw": "ValueError: it_mw takes one value, not 2",
                         "list_lng_capex": "ValueError: lng_capex_mm takes one value, not 2"}
    # H30: arithmetic stated in the notes of the cited table copy.
    rows = {r["key"]: r for r in cy["cited"]["arithmetic"]}
    assert len(rows) == 10 and all(r["operands_in_note"] for r in rows.values())
    for key, r in rows.items():
        if key == "it_rate_mm_per_mw":  # the note gives 29, rounded to 30 by judgement
            assert r["value"] == pytest.approx(29) and r["table"] == 30
        else:
            assert r["value"] == pytest.approx(r["table"], rel=1e-12), key
    # LNG pre-tax NPV at 8 % of the cited copy: phased capital plus a 20-year annuity from index 4.
    x = cy["cited"]["lng_inputs"]
    v = 1 / 1.08
    capital = -x["lng_capex_mm"] * sum(p * v ** (i + 0.5) for i, p in enumerate(x["facility_phasing"]))
    n = x["lng_contract_years"]
    annuity = (x["lng_fee_revenue_mm_per_year"] - x["lng_om_mm_per_year"]) * v ** 4.5 * (1 - v**n) / (1 - v)
    assert cy["cited"]["lng_terminal"]["npv_pre_tax_usd_bn"]["8%"] * 1e3 == pytest.approx(capital + annuity, rel=1e-9)


def test_campus_run_oracle_on_committed_and_replayed_results():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_campus_run_oracle(data["campus_run"])
    assert_campus_run_oracle(builder().calculate()["campus_run"])


def test_landlord_without_rent_conversion_fails_oracle():
    case = builder().calculate()["campus_run"]
    # Rent taken as USD million per MW a year without the 12 / 1,000 conversion changes the landlord NPV.
    case["landlord"]["npv_usd_bn"]["10%"] += 0.001
    with pytest.raises(AssertionError):
        assert_campus_run_oracle(case)


def test_report_records_revision_y():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    (rev_y,) = [c for c in changes if c["revision"] == "Y"]
    assert "load_inputs" in rev_y["change"] and "F29" in rev_y["change"]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H29]" in text and "[H30]" in text and "Table 5o." in text and "Table 5p." in text
    assert "<b>F29, fixed in revision Y.</b>" in text
    assert "Revision Y reviews" in (REPORT / "README.md").read_text(encoding="utf-8")

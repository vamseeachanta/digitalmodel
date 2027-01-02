# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7103)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common import validate

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_geotechnical_module_report.py"
REPORT = ROOT / "docs/reports/modules/geotechnical"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("geotechnical_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def alpha(psi):
    return min(0.5 * psi ** (-0.5 if psi <= 1.0 else -0.25), 1.0)


def shaft(thickness, su, sigma_v, diameter=1.0):
    return math.pi * diameter * thickness * alpha(su / sigma_v) * su


def assert_oracle(data):
    w = data["worked"]
    s = w["single"]
    close(s["alpha"], 0.5 / math.sqrt(0.5))
    close(s["skin_friction_kn"], shaft(20.0, 50.0, 100.0))
    close(s["end_bearing_kn"], 9.0 * 50.0 * math.pi / 4.0)
    close(s["total_capacity_kn"], shaft(20.0, 50.0, 100.0) + 9.0 * 50.0 * math.pi / 4.0)
    assert round(s["total_capacity_kn"], 3) == 2574.871
    layers = [(10.0, 30.0, 60.0), (15.0, 60.0, 150.0), (5.0, 100.0, 80.0)]
    m = w["multilayer"]
    close(m["skin_friction_kn"], sum(shaft(*x) for x in layers))
    close(m["end_bearing_kn"], 9.0 * 100.0 * math.pi / 4.0)
    close(m["total_capacity_kn"], sum(shaft(*x) for x in layers) + 9.0 * 100.0 * math.pi / 4.0)
    close(m["alpha"], 0.5 * 1.25 ** -0.25)
    for p, x in zip(w["per_layer"], layers):
        close(p["shaft_kn"], shaft(*x))
    r = 1.0 - 2.0 * 0.025
    unplugged = s["end_bearing_kn"] * (1.0 - r * r) + s["skin_friction_kn"] * r
    assert unplugged > s["end_bearing_kn"]
    assert w["walled"]["tip_condition"] == "plugged"
    close(w["walled"]["total_capacity_kn"], s["total_capacity_kn"])
    assert w["f1_negative_diameter"].startswith("ValueError: D must be finite")
    assert w["f2_negative_layer"].startswith("ValueError: layer 2 thickness")
    for p in data["psi_sweep"]:
        su = p["psi"] * 100.0
        close(p["alpha"], alpha(p["psi"]))
        close(p["shaft_kn"], shaft(20.0, su, 100.0))
        close(p["total_kn"], shaft(20.0, su, 100.0) + 9.0 * su * math.pi / 4.0)
    close(data["psi_sweep"][0]["alpha"], 1.0)
    assert_piles_oracle(data)
    assert_resistance_oracle(data)
    assert_readers_oracle(data)
    assert_cpt_oracle(data)


def assert_cpt_oracle(data):
    """Revision E: correct_cpt on a synthetic three-row sounding (kPa input)."""
    rows = data["cpt_correct"]["rows"]
    hand = [(1.04e6, 9.5e5, 100 * 20 / 1040, 150 / 950), (2.06e6, 1.88e6, 100 * 30 / 2060, 200 / 1880)]
    for row, (qt, qn, rf, bq) in zip(rows, hand):
        close(row["qt_pa"], qt)
        close(row["qn_pa"], qn)
        close(row["rf_percent"], rf)
        close(row["bq"], bq)
        assert row["status"] == "EVALUATED"
    assert [rows[2][k] for k in ("qt_pa", "qn_pa", "rf_percent", "bq")] == [None] * 4
    assert rows[2]["status"] == "NOT_EVALUATED"
    assert data["cpt_correct"]["f20_infinite_u2"] == "ValueError: u2 must be finite"
    assert_normalise_oracle(data)


def assert_normalise_oracle(data):
    """Revision F: normalise_cpt on the revision E rows, R09 eqs. 2 and 5-7 by hand."""
    nc = data["cpt_normalise"]
    pa = 1.0e5
    hand = [(950e3, 20e3, 40e3), (1880e3, 30e3, 80e3)]
    for row, (qn, fs, sv) in zip(nc["1990"], hand):
        q, fr = qn / sv, 100 * fs / qn
        close(row["qtn"], q)
        close(row["fr_percent"], fr)
        close(row["ic"], math.hypot(3.47 - math.log10(q), math.log10(fr) + 1.22))
        assert row["stress_exponent"] == 1.0
    assert nc["1990"][0]["zone"].startswith("4:") and nc["1990"][1]["zone"].startswith("5:")
    for row, (qn, fs, sv) in zip(nc["2009"], hand):
        n = row["stress_exponent"]
        q = (qn / pa) * (pa / sv) ** n
        ic = math.hypot(3.47 - math.log10(q), math.log10(100 * fs / qn) + 1.22)
        assert row["qtn"] == pytest.approx(q, rel=1e-12)
        assert row["ic"] == pytest.approx(ic, rel=1e-12)
        # The returned n is the R09 eq. 7 fixed point of its own Ic.
        assert n == pytest.approx(0.381 * ic + 0.05 * sv / pa - 0.15, abs=1e-9)
        assert row["status"] == "EVALUATED"
    assert round(nc["2009"][0]["stress_exponent"], 3) == 0.876
    for method in ("1990", "2009"):
        assert nc[method][2]["status"] == "NOT_EVALUATED" and nc[method][2]["qtn"] is None
    assert nc["budget_one"]["status"] == "NOT_EVALUATED"


def assert_readers_oracle(data):
    """Revision D: gef_cpt and ags4_cpt unit conversion, voids and area ratio."""
    rd = data["cpt_readers"]
    gef = rd["gef"]
    assert gef["depth_m"] == [1.0, 2.0]
    for got, expected in zip(gef["qc_pa"], (1.5e6, 3.0e6)):
        close(got, expected)
    for got, expected in zip(gef["fs_pa"], (2.0e4, 4.5e4)):
        close(got, expected)
    close(gef["u2_pa"][0], 1.0e5)
    assert gef["u2_pa"][1] is None
    assert gef["dropped_void_rows"] == [2]
    assert gef["area_ratio_source"] == "caller"
    close(gef["area_ratio"], 0.8)
    ags = rd["ags4"]
    assert ags["depth_m"] == [1.0, 2.0]
    for got, expected in zip(ags["qc_pa"], (2.5e6, 3.0e6)):
        close(got, expected)
    for got, expected in zip(ags["fs_pa"], (3.0e4, 4.0e4)):
        close(got, expected)
    for got, expected in zip(ags["u2_pa"], (5.0e4, 6.5e4)):
        close(got, expected)
    close(ags["area_ratio"], 0.80)
    assert rd["f16_boolean_cell"].startswith("GEFCPTError: coneResistance: True is not a number")
    assert rd["f16_text_cell"].startswith("GEFCPTError: coneResistance: '1.5' is not a number")
    assert rd["f17_boolean_ratio"].startswith("GEFCPTError: area ratio")
    assert rd["f18_gef_huge_integer"].startswith("GEFCPTError: coneResistance:")
    assert rd["f18_ags4_huge_integer"].startswith("AGS4CPTError: SCPT_RES:")


def assert_resistance_oracle(data):
    """Revision C: pile_resistance kernels on synthetic caller coefficients."""
    pr = data["pile_resistance"]
    lat = pr["sand_lateral"]
    close(lat["shallow_kn_m"], (3.0 * 5.0 + 2.0 * 2.0) * 50.0)
    close(lat["deep_kn_m"], 40.0 * 2.0 * 50.0)
    close(lat["ultimate_kn_m"], 950.0)
    close(pr["capped_friction_kpa"][0], 0.8 * math.tan(math.radians(30.0)) * 100.0)
    close(pr["capped_friction_kpa"][1], 50.0)
    close(pr["curve_friction_kpa"], 25.0 + 15.0 * 25.0 / 50.0)
    rg = pr["rigid"]
    close(rg["capacity_kn"], (5.0 * 4 + 10.0 * 2 + 0.0 + 10.0 * 2) / 3.0)
    assert rg["reversal_flags"] == [0, 0, 0, 1]
    close(rg["force_residual_kn"], 5.0 + 10.0 + 10.0 - 10.0 - 20.0)
    close(rg["moment_residual_kn_m"], -5.0 + 10.0 + 30.0 - 50.0)
    ax = pr["axial"]
    inner, steel = math.pi * 0.95**2, math.pi * (1.0 - 0.95**2)
    internal, full, annulus = 5000.0 * 0.95, 2000.0 * math.pi, 3000.0 * steel
    close(ax["open_end_bearing_kn"], min(internal + annulus, full))
    close(ax["closed_compression_kn"], 5000.0 + full - 500.0)
    close(ax["uplift_kn"], 6500.0)
    close(ax["suction_differential_kpa"], (5000.0 + internal + annulus - 500.0) / inner)
    assert pr["f11_huge_integer"].startswith("ValueError: element_force_kn must be finite")
    assert pr["f12_plain_tuples"].startswith("ValueError: nodes must be ResistanceNode")
    assert pr["f13_overflow"].startswith("ValueError: shallow_kn_m overflowed")


def assert_piles_oracle(data):
    """Revision B: clay over medium dense over dense sand, Table 1 values."""
    pl = data["piles"]
    clay = math.pi * 10.0 * alpha(30.0 / 40.0) * 30.0
    medium = math.pi * 10.0 * min(0.37 * 120.0, 81.0)
    dense = math.pi * 10.0 * min(0.46 * 280.0, 96.0)
    shaft_kn = clay + medium + dense
    plugged = min(40.0 * 280.0, 10000.0) * math.pi / 4.0
    unplugged = plugged * (1.0 - 0.95**2) + shaft_kn * 0.95
    for p, expected in zip(pl["per_layer"], (clay, medium, dense)):
        close(p["shaft_kn"], expected)
    close(pl["mixed"]["skin_friction_kn"], shaft_kn)
    close(pl["mixed"]["end_bearing_kn"], unplugged)
    assert pl["mixed"]["tip_condition"] == "unplugged"
    assert round(pl["mixed"]["total_capacity_kn"], 3) == 10427.888
    close(pl["mixed_closed"]["total_capacity_kn"], shaft_kn + plugged)
    assert pl["f7_negative_diameter"].startswith("ValueError: pile_diameter_m")
    assert pl["f7_negative_bearing"].startswith("ValueError: unit_bearing_kpa")
    assert pl["f7_nan_shaft"].startswith("ValueError: shaft_friction_kn")
    for p in data["sand_sweep"]:
        sv = p["sigma_v_kpa"]
        close(p["unit_friction_kpa"], min(0.46 * sv, 96.0))
        close(p["unit_bearing_kpa"], min(40.0 * sv, 10000.0))
        assert p["friction_limited"] == (0.46 * sv > 96.0)
        assert p["bearing_limited"] == (40.0 * sv > 10000.0)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["single"]["total_capacity_kn"] = 2221.4414690791828  # shaft only, no tip
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_sand_value_fails_oracle():
    data = builder().calculate()
    data["piles"]["mixed"]["end_bearing_kn"] = 7853.981633974483  # plugged, not unplugged
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_resistance_value_fails_oracle():
    data = builder().calculate()
    data["pile_resistance"]["axial"]["open_end_bearing_kn"] = 6283.185307179586  # the cap, which does not bind
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_reader_value_fails_oracle():
    data = builder().calculate()
    data["cpt_readers"]["ags4"]["qc_pa"][0] = 2.5e3  # MN/m2 read as kN/m2
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_cpt_value_fails_oracle():
    data = builder().calculate()
    data["cpt_correct"]["rows"][0]["qt_pa"] = 1.0e6  # qc only, no u2 (1 - a) term
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_normalise_value_fails_oracle():
    data = builder().calculate()
    data["cpt_normalise"]["2009"][0]["qtn"] = data["cpt_normalise"]["1990"][0]["qtn"]  # n = 1
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_cpt_correction_pages():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "qt on p. 23, Rf on p. 27 and qn and Bq on p. 31" in page


def test_sand_conditions_table_matches_required_arguments():
    from dataclasses import fields
    from digitalmodel.geotechnical.cpt import SandConditions

    page = (REPORT / "index.html").read_text(encoding="utf-8")
    row = page.split("<code>cpt.SandConditions</code>")[1].split("</tr>")[0]
    assert ", ".join(field.name for field in fields(SandConditions)) in row


def test_report_records_revision_e():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<td>E</td>" in text and "<b>F20, fixed.</b>" in text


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


def test_report_revisions_keep_msf_and_spudcan_entries_before_combined_change():
    history = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revisions = [row["revision"] for row in history]
    assert len(set(revisions)) == len(revisions)
    changes = {row["revision"]: row["change"] for row in history}
    assert "F36" in changes["AH"]
    assert "Hu et al." in changes["AI"]
    assert "layered envelope" in changes["AJ"]
    assert "excludes clean sand" in changes["AK"]


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def assert_strength_oracle(data):
    """Revision G: Su = qn / Nkt, Dr = sqrt(Qtn / 350), phi' = 17.6 + 11 log10 Qtn."""
    cs = data["cpt_strength"]
    su = cs["undrained"]
    assert [r["status"] for r in su] == ["EVALUATED", "EVALUATED", "NOT_EVALUATED"]
    assert su[0]["value"] == pytest.approx(950e3 / 15.0, rel=1e-12)
    assert su[1]["value"] == pytest.approx(1880e3 / 15.0, rel=1e-12)
    assert su[0]["value"] == pytest.approx(63333.333, abs=1e-3)
    assert cs["undrained_not_confirmed"]["value"] is None
    rows = cs["sand_rows"]
    for r in rows[:2]:
        assert r["ic"] > 1.6
        assert r["relative_density"]["value"] is None
        assert r["friction_angle"]["value"] == pytest.approx(
            17.6 + 11.0 * math.log10(r["qtn"]), rel=1e-12)
    assert rows[2]["friction_angle"]["value"] is None
    cp = cs["clean_point"]
    assert cp["relative_density"]["value"] == pytest.approx(math.sqrt(100.0 / 350.0), rel=1e-12)
    assert cp["relative_density"]["value"] == pytest.approx(0.534522, abs=1e-6)
    assert cp["friction_angle"]["value"] == pytest.approx(39.6, rel=1e-12)
    assert "clean" in cs["not_clean_reason"]
    assert "Ic" in cs["f22_nan_ic"]


def test_committed_strength_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_strength_oracle(data)


def test_api_replay_strength_matches_hand_values():
    assert_strength_oracle(builder().calculate())


def test_wrong_strength_value_fails_oracle():
    data = builder().calculate()
    data["cpt_strength"]["clean_point"]["friction_angle"]["value"] = 39.0
    with pytest.raises(AssertionError):
        assert_strength_oracle(data)


def test_report_records_revision_g_and_f22():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F22, fixed (revision G).</b>", "Table 4g.", "Table 4h.",
                   "Undrained strength and sand state (revision G)"):
        assert marker in text


# Revision H: the drainage screen V = v d / c against caller bands, and the
# database export, repeated from the inputs.
def assert_drainage_oracle(data):
    dr = data["cpt_drainage"]
    i = data["inputs"]["cpt_drainage"]
    v, d = i["rate_m_s"], i["diameter_m"]
    lo, hi = i["bands"]["drained_max"], i["bands"]["undrained_min"]
    for case in dr["cases"]:
        c = case["consolidation_coefficient_m2_s"]
        if case["u2_present"]:
            velocity = v * d / c
            assert case["normalised_velocity"] == pytest.approx(velocity, rel=1e-12)
            regime = ("DRAINED" if velocity <= lo else
                      "UNDRAINED" if velocity >= hi else "PARTIALLY_DRAINED")
            assert (case["regime"], case["status"]) == (regime, "EVALUATED")
        else:
            assert case["normalised_velocity"] is None
            assert (case["regime"], case["status"]) == ("NOT_EVALUATED", "NOT_EVALUATED")
    assert [c["regime"] for c in dr["cases"]] == [
        "UNDRAINED", "PARTIALLY_DRAINED", "DRAINED", "NOT_EVALUATED"]
    assert dr["cases"][0]["normalised_velocity"] == pytest.approx(714.0, rel=1e-12)
    assert dr["without_bands"]["status"] == "NOT_EVALUATED"
    assert dr["without_bands"]["normalised_velocity"] == pytest.approx(714.0, rel=1e-12)
    assert dr["basis_mismatch"]["status"] == "NOT_EVALUATED"
    assert dr["correction"]["corrected_resistance_pa"] is None
    ex = dr["export"]
    # Per point: 5 measured, 3 stress, 4 corrected, 6 normalised, 8 drainage,
    # 1 backbone, Su, Dr and phi' = 30 rows; three points.
    assert ex["row_count"] == 3 * 30 == ex["distinct_row_ids"]
    assert float(ex["qt_row0"]) == pytest.approx(1000e3 + 200e3 * (1 - 0.8), rel=1e-12)
    assert ex["regime_rows"] == ["UNDRAINED", "DRAINED", "NOT_EVALUATED"]
    assert ex["u2_row2"] == "NOT_EVALUATED"
    assert ex["su_row0"] == repr(950e3 / 15.0)
    assert ex["round_trip_equal"] is True
    # NOT_EVALUATED rows: 5 m and 10 m each lack the backbone and Dr (2 + 2);
    # 15 m, without u2, lacks u2 1, corrected 4, normalised 5, velocity and
    # regime 2, backbone 1, Su, Dr and phi' 3 = 16; total 20.
    assert ex["not_evaluated_rows"] == 2 + 2 + (1 + 4 + 5 + 2 + 1 + 3) == 20
    # The correction keeps the measured qn at 5 m: qt - sigma_v = 950 kPa.
    assert dr["correction"]["measured_resistance_pa"] == pytest.approx(950e3, rel=1e-12)
    assert dr["correction"]["status"] == "NOT_EVALUATED"


def test_committed_drainage_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_drainage_oracle(data)


def test_api_replay_drainage_matches_hand_values():
    assert_drainage_oracle(builder().calculate())


def test_wrong_drainage_value_fails_oracle():
    data = builder().calculate()
    data["cpt_drainage"]["cases"][1]["regime"] = "DRAINED"
    with pytest.raises(AssertionError):
        assert_drainage_oracle(data)


def test_report_records_revision_h():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("Drainage screen and database export (revision H)", "Table 4i.", "Table 4j."):
        assert marker in text


@pytest.mark.parametrize("path, value", [
    (("export", "not_evaluated_rows"), 19),
    (("correction", "measured_resistance_pa"), 900e3),
])
def test_wrong_drainage_count_or_qn_fails_oracle(path, value):
    data = builder().calculate()
    data["cpt_drainage"][path[0]][path[1]] = value
    with pytest.raises(AssertionError):
        assert_drainage_oracle(data)


def test_section_8_lists_drainage_screen_as_worked():
    # After-merge read of #7645: section 8 still called the revision H work
    # "inventoried, not worked".
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert ("(the drainage screen and <code>to_database_rows</code> are inventoried, "
            "not worked)") not in text
    section = text.partition('<h2 id="s8">')[2].partition('<h2 id="s9">')[0]
    limits = section.partition("<li>NOT_EVALUATED:")[2].partition("</li>")[0]
    assert ("CPT-based methods are not covered), CPT interpretation beyond "
            "<code>correct_cpt</code>, <code>normalise_cpt</code>, <code>undrained_strength</code>, "
            "<code>sand_state</code>, <code>assess_drainage</code>, "
            "<code>correct_partial_drainage</code> and <code>to_database_rows</code>, "
            "the quantitative partial-drainage correction (no published backbone fit "
            "is held), published drainage bands") in limits


def assert_drivability_oracle(data):
    """Revision I: pile_drivability discretisation, free rod and impact ledger by hand."""
    dv = data["drivability"]
    p = dv["inputs"]["pile"]
    dx = p["length_m"] / p["segments"]
    mass = p["density_kg_m3"] * p["area_m2"] * dx
    k = p["youngs_modulus_pa"] * p["area_m2"] / dx
    close(dx, 2.5)
    close(mass, 196.25)
    close(k, 8.0e8)
    lp = dv["pile"]
    for got, want in zip(lp["masses_kg"], [mass / 2, mass, mass, mass, mass / 2]):
        close(got, want)
    assert len(lp["masses_kg"]) == p["segments"] + 1
    assert len(lp["stiffnesses_n_m"]) == p["segments"]
    for got in lp["stiffnesses_n_m"]:
        close(got, k)
    close(lp["recommended_time_step_s"], 0.1 * math.sqrt((mass / 2) / k))
    close(lp["settling_window_s"],
          2 * (2 * math.sqrt(1.5 * mass / k) + (p["segments"] - 2) * math.sqrt(2 * mass / k)))
    # Free rod at a uniform 1 m/s: rigid translation, no stress, kinetic energy of the total mass.
    fr = dv["free_rod"]
    free = dv["inputs"]["free_rod"]
    v0 = validate.positive("free velocity", free["velocity_m_s"])
    t = validate.positive("free duration", free["duration_s"])
    close(validate.positive("free time step", free["time_step_s"]), 2e-5)
    assert len(fr["final_displacement_m"]) == p["segments"] + 1
    for got in fr["final_displacement_m"]:
        assert got == pytest.approx(v0 * t, rel=1e-9)
    assert validate.non_negative("free stress", fr["max_abs_stress_pa"]) == 0.0
    assert validate.non_negative("free residual", fr["max_abs_residual_j"]) <= 1e-12 * fr["kinetic_j"]
    close(fr["kinetic_j"], 0.5 * p["density_kg_m3"] * p["area_m2"] * p["length_m"] * v0**2)
    # Impact on the free pile: ram speed from the delivered energy, momentum conserved.
    im, h = dv["impact"], dv["inputs"]["hammer"]
    close(validate.positive("impact time step", h["time_step_s"]), 2e-5)
    close(validate.positive("cushion stiffness", h["cushion_stiffness_n_m"]), 1e9)
    duration = validate.positive("impact duration", h["duration_s"])
    # OpenStax University Physics Vol. 1, §§7.2, 8.1, 12.3 and 17.2.
    ram_speed = math.sqrt(2 * h["energy_j"] / h["mass_kg"])
    close(im["ram_velocity_m_s"], ram_speed)
    close(im["initial_energy_j"], h["energy_j"])
    assert im["momentum_end_kg_m_s"] == pytest.approx(h["mass_kg"] * ram_speed, rel=1e-9)
    # Rounding-level ledger: 1e-12 of the 1e4 J blow is 1e-8 J (the API gives about 2.2e-11 J).
    assert validate.non_negative("impact residual", im["max_abs_residual_j"]) <= 1e-12 * h["energy_j"]
    assert im["settled"] is False and im["permanent_set_m"] is None
    # Continuous rod before the toe reflection (2L/c = 3.96 ms, run = 2 ms).
    # Z = EA/c = A*sqrt(rho*E). The ram only slows, so dF/dt = k(v - F/Z) <= 0
    # at F = Z*v0. This is a reference bound for this mesh and blow.
    wave_speed = math.sqrt(p["youngs_modulus_pa"] / p["density_kg_m3"])
    impedance = p["youngs_modulus_pa"] * p["area_m2"] / wave_speed
    assert wave_speed == pytest.approx(5047.5, rel=1e-4)
    transit = p["length_m"] / wave_speed
    assert transit < duration < 2 * transit
    close(impedance * ram_speed, 1252996.408614167)
    peak = validate.positive("peak cushion force", im["peak_cushion_force_n"])
    assert peak <= impedance * ram_speed
    # The head segment exceeds Z*v0/A by 3.8 % on this four-segment mesh.
    stresses = validate.non_negative_values("peak stresses", im["max_compressive_stress_pa"])
    assert stresses.shape == (p["segments"],)
    # All segments see compression in this blow (L/c < 2 ms). Each spring's
    # energy (stress*A)^2/(2*k) cannot exceed the delivered 10 kJ.
    assert np.all(stresses > 0)
    assert stresses.max() <= math.sqrt(2 * k * h["energy_j"]) / p["area_m2"]
    rf = dv["refusals"]
    assert rf["pile length True (F23)"].startswith("ValueError: length must be a finite real number")
    assert rf["hammer mass True (F23)"].startswith("ValueError: hammer mass must be a finite real number")
    assert rf["pile length 10**400 (F24)"].startswith("ValueError: length must be a finite real number")
    assert rf["pile length '10' (F24)"].startswith("ValueError: length must be a finite real number")


def test_committed_drivability_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_drivability_oracle(data)


def test_api_replay_drivability_matches_hand_values():
    assert_drivability_oracle(builder().calculate())


@pytest.mark.parametrize("bad", [0, 1e300, float("nan"), True, None, -1.0, "1.2e6",
                                 np.True_, np.timedelta64(1238887, "s"), complex(1.2e6, 0)])
def test_drivability_oracle_refuses_bad_cushion_force(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["drivability"]["impact"]["peak_cushion_force_n"] = bad
    with pytest.raises((AssertionError, TypeError, ValueError)):
        assert_drivability_oracle(data)


@pytest.mark.parametrize("bad", [float("nan"), True, None, -1.0, 0.0, 1e300, "1e8",
                                 math.nextafter(4e8, math.inf), complex(1e8, 0)])
def test_drivability_oracle_refuses_bad_peak_stress(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["drivability"]["impact"]["max_compressive_stress_pa"][-1] = bad
    with pytest.raises((AssertionError, TypeError, ValueError)):
        assert_drivability_oracle(data)


@pytest.mark.parametrize("kind", [np.float64, np.float32, np.int64, int])
def test_drivability_oracle_accepts_numpy_real_types(kind):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    im = data["drivability"]["impact"]
    im["peak_cushion_force_n"] = kind(1238887)
    im["max_compressive_stress_pa"] = [kind(x) for x in im["max_compressive_stress_pa"]]
    assert_drivability_oracle(data)


def test_drivability_oracle_refuses_missing_stress():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    impact = data["drivability"]["impact"]
    impact["max_compressive_stress_pa"].pop()
    with pytest.raises(AssertionError):
        assert_drivability_oracle(data)
    del impact["max_compressive_stress_pa"]
    with pytest.raises(KeyError):
        assert_drivability_oracle(data)


@pytest.mark.parametrize(("group", "field", "bad"), [
    ("impact", "max_abs_residual_j", math.nextafter(1e-8, math.inf)),
    ("impact", "max_abs_residual_j", -1e-12),
    ("impact", "max_abs_residual_j", False),
    ("pile", "stiffnesses_n_m", []),
    ("free_rod", "final_displacement_m", []),
    ("free_rod", "max_abs_stress_pa", False),
    ("free_rod", "max_abs_residual_j", float("nan")),
    ("free_rod", "max_abs_residual_j", 1.0),
    ("hammer", "duration_s", -0.002),
    ("hammer", "duration_s", False),
    ("hammer", "duration_s", 10 / math.sqrt(2e11 / 7850)),
    ("hammer", "duration_s", 20 / math.sqrt(2e11 / 7850)),
    ("hammer", "cushion_stiffness_n_m", None),
    ("hammer", "time_step_s", 0),
    ("free_rod", "time_step_s", "0.00002"),
    ("free_rod", "velocity_m_s", True),
])
def test_drivability_oracle_refuses_invalid_case(group, field, bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    dv = data["drivability"]
    target = dv["inputs"] if field in dv["inputs"].get(group, {}) else dv
    assert field in target[group]
    target[group][field] = bad
    with pytest.raises((AssertionError, TypeError, ValueError)):
        assert_drivability_oracle(data)


def test_drivability_oracle_impact_limits():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    impact = data["drivability"]["impact"]
    limit = 0.01 * math.sqrt(7850 * 2e11) * math.sqrt(10)
    impact["peak_cushion_force_n"] = limit
    impact["max_abs_residual_j"] = 1e-8
    impact["max_compressive_stress_pa"][0] = 4e8
    assert_drivability_oracle(data)
    impact["peak_cushion_force_n"] = math.nextafter(limit, math.inf)
    with pytest.raises(AssertionError):
        assert_drivability_oracle(data)


def test_wrong_drivability_value_fails_oracle():
    data = builder().calculate()
    data["drivability"]["pile"]["stiffnesses_n_m"][0] *= 1.001
    with pytest.raises(AssertionError):
        assert_drivability_oracle(data)


def test_overstated_cushion_force_fails_oracle():
    # After-merge read of #7669: a cushion force 10 % high survived the oracle.
    data = builder().calculate()
    data["drivability"]["impact"]["peak_cushion_force_n"] *= 1.10
    with pytest.raises(AssertionError):
        assert_drivability_oracle(data)


def test_report_records_revision_i_and_f23_f24():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F23, fixed (revision I).</b>", "<b>F24, fixed (revision I).</b>",
                   "Table 4k.", "Table 4l.", "<td>I</td>", "pile_drivability"):
        assert marker in page


def _scour_factor(kc, m):
    """Equations 14 to 16 of Larsen, Fuhrman and Sumer (2016), transcribed independently."""
    if m > 0.7:
        return 1.0
    if m <= 0.4:
        a, b = 0.557 - 0.912 * (m - 0.25) ** 2, -1.14 + 2.24 * (m - 0.25) ** 2
    else:
        a, b = -2.14 * m + 1.46, 3.3 * m - 2.5
    return 5.0 / 3.0 * kc**a * math.exp(2.3 * b)


def assert_scour_oracle(data):
    """Revision J: pipeline_scour against the published example and hand arithmetic."""
    ps = data["pipeline_scour"]
    ex = ps["published_example"]
    m, kc = 0.43 / (0.43 + 0.86), 0.86 * 10.0 / 0.3
    close(ex["current_ratio"], m)
    close(ex["keulegan_carpenter"], kc)
    close(ex["wave_factor"], _scour_factor(kc, m))
    close(ex["scour_depth_m"], 0.6 * 0.3 * _scour_factor(kc, m))
    close(ex["standard_deviation_m"], 0.2 * 0.3 * _scour_factor(kc, m))
    # printed on page 31: F 0.80, Se/D 0.48 +/- 0.16, Se 0.14 +/- 0.05 m
    assert ex["wave_factor"] == pytest.approx(0.80, abs=0.01)
    assert ex["scour_depth_m"] / 0.3 == pytest.approx(0.48, abs=0.01)
    assert ex["scour_depth_m"] == pytest.approx(0.14, abs=0.005)
    assert ex["in_checked_range"] is True
    cur = ps["current_only"]
    close(cur["scour_depth_m"], 0.18)
    close(cur["standard_deviation_m"], 0.06)
    assert (cur["current_ratio"], cur["wave_factor"]) == (1.0, 1.0)
    wav = ps["waves_only"]
    close(wav["keulegan_carpenter"], 25.0)
    close(wav["scour_depth_m"], 0.6 * 0.3 * 5.0 / 3.0 * 25.0**0.5 * math.exp(-2.3))
    # 0.6 x 5/3 = 1, so S/D = exp(-2.3) KC**0.5 = 0.100259 x 5
    assert round(wav["scour_depth_m"] / 0.3, 6) == 0.501294
    b = ps["branch_edges"]
    close(b["m_0.4_lower"], _scour_factor(28.5, 0.4))
    close(b["m_0.4_upper"], 5.0 / 3.0 * 28.5 ** (-2.14 * 0.4 + 1.46) * math.exp(2.3 * (3.3 * 0.4 - 2.5)))
    close(b["m_0.7"], _scour_factor(28.5, 0.7))
    assert b["m_0.7_above"] == 1.0
    assert b["m_0.4_upper"] > b["m_0.4_lower"] and b["m_0.7"] < 1.0
    rf = ps["refusals"]
    assert rf["waves without a period"].startswith("ValueError: wave_period_s is required")
    assert rf["current ratio 1.1"].startswith("ValueError: current_ratio must not exceed 1")
    assert rf["diameter True"].startswith("ValueError: pipe_diameter_m must be a number")


def test_committed_scour_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_scour_oracle(data)


def test_api_replay_scour_matches_hand_values():
    assert_scour_oracle(builder().calculate())


def test_wrong_scour_value_fails_oracle():
    data = builder().calculate()
    data["pipeline_scour"]["published_example"]["wave_factor"] *= 1.001
    with pytest.raises(AssertionError):
        assert_scour_oracle(data)


def test_report_records_revision_j_and_f25():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F25, open (revision J).</b>", "Table 4m.", "Table 4n.", "<td>J</td>",
                   "pipeline_scour"):
        assert marker in page


def _reese(phi_deg, k0):
    """Reese, Cox and Koop (1974) wedge and flow coefficients, transcribed independently."""
    p = math.radians(phi_deg)
    a, b = p / 2.0, math.pi / 4.0 + p / 2.0
    ka = math.tan(math.pi / 4.0 - p / 2.0) ** 2
    c1 = (k0 * math.tan(p) * math.sin(b) / (math.tan(b - p) * math.cos(a))
          + math.tan(b) ** 2 * math.tan(a) / math.tan(b - p)
          + k0 * math.tan(b) * (math.tan(p) * math.sin(b) - math.tan(a)))
    return c1, math.tan(b) / math.tan(b - p) - ka, ka * (math.tan(b) ** 8 - 1.0) + k0 * math.tan(p) * math.tan(b) ** 4


def assert_monopile_scour_oracle(data):
    """Revision K: monopile_scour_lateral closed forms and the post-scour stress."""
    ms = data["monopile_scour"]
    c1, c2, c3 = ms["reese_k0_zero_phi30"]
    close(c1, 3.0 * math.sqrt(3.0) * math.tan(math.radians(15.0)))
    close(c2, 3.0 - 1.0 / 3.0)
    close(c3, 80.0 / 3.0)
    for got, want in zip(ms["reese_shen"], _reese(39.0, 0.4)):
        close(got, want)
    g = ms["general_scour"]
    # Shen D = 3 m case, head 3 m above the seabed, general scour 1.5 D = 4.5 m.
    close(g["soil_top_m"], 3.0 + 4.5)
    close(g["equivalent_depth_at_10m"], 10.0 - 7.5)
    close(g["unscoured_equivalent_depth_at_10m"], 10.0 - 3.0)
    assert g["soil_nodes"] == round((27.0 - 7.5) / 0.1) + 1
    assert g["unscoured_soil_nodes"] == round((27.0 - 3.0) / 0.1) + 1
    s = ms["post_scour_stress"]
    close(s["general_2.5m_kpa"], 10.4 * 2.5)
    assert s["local_at_base_kpa"] == 0.0
    # Far field: the removed load (ramp of width 6 m and the pile disc, unit
    # weight times Sd = 46.8 kPa) acts as a point deficit
    # dQ = 46.8 x (2 pi x 10.5 + pi x 2.25) = 3418.3 kN at 200 m depth:
    # sigma = 10.4 z + 46.8 - 3 dQ / (2 pi z^2).
    dq = 46.8 * (2.0 * math.pi * 10.5 + math.pi * 1.5**2)
    far = 10.4 * 200.0 + 46.8 - 3.0 * dq / (2.0 * math.pi * 200.0**2)
    assert s["far_field_refined_kpa"] == pytest.approx(far, abs=1e-3)
    assert 10.4 * 200.0 < s["far_field_default_kpa"] < 10.4 * 200.0 + 46.8
    rf = ms["refusals"]
    assert rf["friction angle True (F26)"].startswith("ValueError:")
    assert rf["friction angle '39' (F26)"].startswith("ValueError:")
    assert rf["friction angle 90"].startswith("ValueError: friction angle must be in (0, 90)")
    assert rf["scoured base case"].startswith("ValueError: case must be the unscoured pile")


def test_committed_monopile_scour_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_monopile_scour_oracle(data)


def test_api_replay_monopile_scour_matches_hand_values():
    assert_monopile_scour_oracle(builder().calculate())


def test_wrong_monopile_scour_value_fails_oracle():
    data = builder().calculate()
    data["monopile_scour"]["reese_shen"][0] *= 1.001
    with pytest.raises(AssertionError):
        assert_monopile_scour_oracle(data)


def test_report_records_revision_k_and_f26():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F26, fixed (revision K).</b>", "Table 4p.", "Table 4q.", "<td>K</td>",
                   "monopile_scour_lateral"):
        assert marker in page


def assert_scour_screen_oracle(data):
    # Revision L, synthetic inputs: tau_cr = theta (rho_s - rho_w) g d50 and
    # u*_cr = sqrt(tau_cr / rho_w) (USACE HEC-RAS v6.4.1, 2023, eq. 132 and
    # section 2.13.1); Ucrit = 31.08 sqrt(theta) h^(1/6) d50^(1/3) (FHWA-RD-03-052,
    # 2005, ch. 5, eq. 3, SI); KC = Uw T / D; m = Uc / (Uc + Uw).
    ss = data["scour_screen"]
    mo, pi = ss["inputs"]["motion"], ss["inputs"]["pipeline"]
    tau = (mo["critical_shields_parameter"] * (mo["sediment_density_kg_m3"] - mo["water_density_kg_m3"])
           * mo["gravity_ms2"] * mo["sediment_d50_m"])
    close(tau, 0.14984775)
    close(ss["motion"]["critical_shear_stress_pa"], tau)
    close(ss["motion"]["critical_shear_velocity_ms"], math.sqrt(tau / mo["water_density_kg_m3"]))
    ucr = (31.08 * math.sqrt(pi["critical_shields_parameter"]) * pi["water_depth_m"] ** (1.0 / 6.0)
           * (pi["sediment_d50_mm"] / 1000.0) ** (1.0 / 3.0))
    p = ss["pipeline"]
    close(p["critical_velocity_ms"], ucr)
    close(p["keulegan_carpenter"], pi["wave_orbital_velocity_ms"] * pi["wave_period_s"] / pi["pipe_od_m"])
    close(p["current_wave_ratio"], pi["current_velocity_ms"]
          / (pi["current_velocity_ms"] + pi["wave_orbital_velocity_ms"]))
    assert p["sediment_motion_status"] == (
        "AT_OR_ABOVE_THRESHOLD" if pi["current_velocity_ms"] >= ucr else "BELOW_THRESHOLD")
    assert p["scour_depth_m"] is None and p["status"] == "NOT_EVALUATED"
    no_flow = ss["no_flow"]
    assert no_flow["scour_depth_m"] == 0.0 and no_flow["status"] == "NO_FLOW"
    rf = ss["refusals"]
    for key in ("pipe diameter True (F27)", "burial ratio True (F27)", "grain size True (F27)",
                "grain size '0.2' (F27)"):
        assert rf[key].startswith("ValueError:"), key


def test_committed_scour_screen_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_scour_screen_oracle(data)


def test_api_replay_scour_screen_matches_hand_values():
    assert_scour_screen_oracle(builder().calculate())


def test_wrong_scour_screen_value_fails_oracle():
    data = builder().calculate()
    data["scour_screen"]["pipeline"]["critical_velocity_ms"] *= 1.001
    with pytest.raises(AssertionError):
        assert_scour_screen_oracle(data)


def test_report_records_revision_l_and_f27():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F27, fixed (revision L).</b>", "Table 4r.", "Table 4s.", "<td>L</td>",
                   "pipeline_scour_depth"):
        assert marker in page


def assert_hec18_oracle(data):
    # Revision M, synthetic inputs: FHWA-HIF-12-003 (2012) Eq. 7.3 with
    # K1 = K2 = 1, ys/a = 2 K3 (y1/a)^0.35 Fr1^0.43, Fr1 = V1 / sqrt(9.81 y1),
    # and the Eq. 7.2 cap of 2.4 for Fr1 <= 0.8 (K3 1.1 for clear water, Table 7.3).
    h = data["hec18"]
    for key in ("uncapped", "capped"):
        case = h["inputs"][key]
        fr = case["current_velocity_ms"] / math.sqrt(9.81 * case["water_depth_m"])
        raw = 2.0 * 1.1 * (case["water_depth_m"] / case["pile_diameter_m"]) ** 0.35 * fr ** 0.43
        cap = 2.4 if fr <= 0.8 else 3.0
        r = h[key]
        close(r["froude_number"], fr)
        close(r["uncapped_scour_depth_m"], raw * case["pile_diameter_m"])
        close(r["scour_to_diameter_ratio"], min(raw, cap))
        close(r["scour_depth_m"], min(raw, cap) * case["pile_diameter_m"])
    assert h["uncapped"]["scour_depth_m"] == pytest.approx(3.432437063, abs=1e-9)
    assert h["capped"]["scour_to_diameter_ratio"] == 2.4
    assert h["no_flow"]["scour_depth_m"] == 0.0
    assert "7.4" in h["wide_pier"]
    for key, message in h["refusals"].items():
        assert message.startswith("ValueError:"), key


def test_committed_hec18_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_hec18_oracle(data)


def test_api_replay_hec18_matches_hand_values():
    assert_hec18_oracle(builder().calculate())


def test_wrong_hec18_value_fails_oracle():
    data = builder().calculate()
    data["hec18"]["uncapped"]["scour_depth_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_hec18_oracle(data)


def test_report_records_revision_m_and_f28():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F28, fixed (revision M).</b>", "Table 4t.", "Table 4u.", "<td>M</td>",
                   "monopile_scour_depth_hec18"):
        assert marker in page


def assert_legacy_scour_oracle(data):
    # Revision N, synthetic inputs: FHWA-RD-03-052 (2005) ch. 5 eq. 3,
    # Ucrit = 31.08 sqrt(theta_cr) h^(1/6) d50^(1/3) (SI), for the legacy monopile
    # screen; Ns = U / sqrt(g d50 (rho_r / rho_w - 1)) and t = n d50 for rock armour.
    n = data["legacy_scour"]
    m = n["inputs"]["monopile"]
    uc = 31.08 * math.sqrt(m["critical_shields_parameter"]) * m["water_depth_m"] ** (1 / 6) \
        * (m["sediment_d50_mm"] / 1000.0) ** (1 / 3)
    for key, status in (("above", "AT_OR_ABOVE_THRESHOLD"), ("below", "BELOW_THRESHOLD")):
        r = n["monopile"][key]
        close(r["critical_velocity_ms"], uc)
        assert r["sediment_motion_status"] == status
        assert r["scour_depth_m"] is None and r["status"] == "NOT_EVALUATED"
    assert n["monopile"]["no_flow"]["scour_depth_m"] == 0.0
    assert n["monopile"]["no_flow"]["reason"].startswith(
        "Missing motion inputs: sediment_d50_mm, critical_shields_parameter. ")
    a = n["inputs"]["rock"]
    ns = a["current_velocity_ms"] / math.sqrt(
        a["gravity_ms2"] * a["rock_d50_m"] * (a["rock_density_kg_m3"] / a["water_density_kg_m3"] - 1.0))
    for key, status in (("pass", "PASS"), ("fail", "FAIL")):
        r = n["rock"][key]
        close(r["stability_number"], ns)
        close(r["thickness_m"], a["layer_count"] * a["rock_d50_m"])
        assert r["stability_status"] == status and r["status"] == "NOT_EVALUATED"
    assert n["rock"]["missing"]["stability_number"] is None
    assert n["monopile"]["above"]["critical_velocity_ms"] == pytest.approx(0.694587260, abs=1e-9)
    assert n["rock"]["pass"]["stability_number"] == pytest.approx(0.694434643, abs=1e-9)
    for key, message in n["refusals"].items():
        assert message.startswith("ValueError:"), key


def test_committed_legacy_scour_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_legacy_scour_oracle(data)


def test_api_replay_legacy_scour_matches_hand_values():
    assert_legacy_scour_oracle(builder().calculate())


def test_wrong_legacy_scour_value_fails_oracle():
    data = builder().calculate()
    data["legacy_scour"]["rock"]["pass"]["stability_number"] *= 1.001
    with pytest.raises(AssertionError):
        assert_legacy_scour_oracle(data)


def test_report_records_revision_n_and_f29():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F29, fixed (revision N).</b>", "Table 4v.", "Table 4w.", "<td>N</td>",
                   "rock_armour_thickness"):
        assert marker in page


def assert_soft_clay_py_oracle(data):
    # Revision O, synthetic inputs: Matlock (OTC 1204, 1970) as held in soft_clay_py,
    # pu = min((3 Su + sigma'v) D + J Su z, 9 Su D), y50 = 2.5 eps50 D,
    # zr = 6 D / (gamma' D / Su + J); p = 0.5 pu (y / y50)^(1/3), cyclic cap 0.72 pu.
    o = data["soft_clay_py"]
    s = o["inputs"]
    su, g, e50, j, d, z = (s["su_kpa"], s["effective_unit_weight_kn_m3"], s["eps50"],
                           s["j"], s["diameter_m"], s["depth_m"])
    pu = min((3 * su + g * z) * d + j * su * z, 9 * su * d)
    y50 = 2.5 * e50 * d
    zr = max(6 * d / (g * d / su + j), 2.5 * d)
    st, cy = o["static"], o["cyclic"]
    close(st["ultimate_kn_m"], pu)
    close(st["y50_m"], y50)
    close(st["transition_depth_m"], zr)
    for y, p in zip(s["displacements_m"], st["resistances_kn_m"]):
        close(p, pu * min(0.5 * (y / y50) ** (1 / 3), 1.0))
    for y, p in zip(s["displacements_m"], cy["resistances_kn_m"]):
        r = y / y50
        if r <= 3:
            expected = pu * min(0.5 * r ** (1 / 3), 0.72)
        else:
            expected = pu * 0.72 * (1 - (1 - min(z / zr, 1.0)) * min((r - 3) / 12, 1.0))
        close(p, expected)
    n, b1, b2 = s["cycles"], s["strength_exponent"], s["stiffness_exponent"]
    sud = su * n ** -b1
    pud = min((3 * sud + g * z) * d + j * sud * z, 9 * sud * d)
    dg = o["degraded"]
    close(dg["strength_factor"], n ** -b1)
    close(dg["ultimate_kn_m"], pud)
    close(dg["y50_m"], y50 * (pud / pu) / n ** -b2)
    assert round(st["ultimate_kn_m"], 3) == 140.000
    assert round(st["transition_depth_m"], 3) == 7.500
    for key, message in o["refusals"].items():
        assert message.startswith("ValueError:"), key


def test_committed_soft_clay_py_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_soft_clay_py_oracle(data)


def test_api_replay_soft_clay_py_matches_hand_values():
    assert_soft_clay_py_oracle(builder().calculate())


def test_wrong_soft_clay_py_value_fails_oracle():
    data = builder().calculate()
    data["soft_clay_py"]["static"]["resistances_kn_m"][1] *= 1.001
    with pytest.raises(AssertionError):
        assert_soft_clay_py_oracle(data)


def test_report_records_revision_o_and_f30():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F30, fixed (revision O).</b>", "Table 4x.", "Table 4y.", "<td>O</td>",
                   "soft_clay_py"):
        assert marker in page


def assert_axial_curves_oracle(data):
    # Revision P, synthetic inputs: clay_tz and clay_qz scale (z/D, t/tult) by D and
    # tult; clay_tz_kraft z = t D/(2 G) ln[(R - Rf t/tult)/(1 - Rf t/tult)];
    # degradation scales resistance by N^-b1 and displacement by N^-b1 / N^-b2.
    o = data["axial_curves"]
    s = o["inputs"]
    t, q, k = s["clay_tz"], s["clay_qz"], s["clay_tz_kraft"]
    d = t["diameter_m"]
    z_tz = [x * d for x, _ in t["normalized_points"]] + [t["residual_displacement_ratio"] * d]
    p_tz = [y * t["ultimate_kpa"] for _, y in t["normalized_points"]]
    p_tz.append(t["residual_ratio"] * t["ultimate_kpa"])
    for a, b in zip(o["clay_tz"]["displacements_m"], z_tz):
        close(a, b)
    for a, b in zip(o["clay_tz"]["resistances_kpa"], p_tz):
        close(a, b)
    n, b1, b2 = s["cycles"], s["strength_exponent"], s["stiffness_exponent"]
    for a, b in zip(o["clay_tz_degraded"]["displacements_m"], z_tz):
        close(a, b * n ** -b1 / n ** -b2)
    for a, b in zip(o["clay_tz_degraded"]["resistances_kpa"], p_tz):
        close(a, b * n ** -b1)
    for a, (x, y) in zip(o["clay_qz"]["displacements_m"], q["normalized_points"]):
        close(a, x * q["diameter_m"])
    for a, (x, y) in zip(o["clay_qz"]["resistances_kpa"], q["normalized_points"]):
        close(a, y * q["ultimate_kpa"])
    assert o["clay_qz"]["resistance_at_negative_kpa"] == 0.0
    tk = [r * k["ultimate_kpa"] for r in k["load_ratios"]]
    zk = [ti * k["diameter_m"] / (2 * k["shear_modulus_kpa"])
          * math.log((k["influence_radius_ratio"] - k["curve_factor"] * r)
                     / (1 - k["curve_factor"] * r)) for r, ti in zip(k["load_ratios"], tk)]
    zk.append(zk[-1] + k["residual_slip_m"])
    tk.append(k["residual_ratio"] * k["ultimate_kpa"])
    for a, b in zip(o["clay_tz_kraft"]["displacements_m"], zk):
        close(a, b)
    for a, b in zip(o["clay_tz_kraft"]["resistances_kpa"], tk):
        close(a, b)
    assert round(o["clay_tz_kraft"]["displacements_m"][-2], 6) == 0.018043
    for key, message in o["refusals"].items():
        assert message.startswith("ValueError:"), key


def test_committed_axial_curves_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_axial_curves_oracle(data)


def test_api_replay_axial_curves_match_hand_values():
    assert_axial_curves_oracle(builder().calculate())


def test_wrong_axial_curve_value_fails_oracle():
    data = builder().calculate()
    data["axial_curves"]["clay_tz_kraft"]["displacements_m"][1] *= 1.001
    with pytest.raises(AssertionError):
        assert_axial_curves_oracle(data)


def test_report_records_revision_p_and_f31_to_f33():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F31, fixed (revision P).</b>", "<b>F32, fixed (revision P).</b>",
                   "<b>F33, fixed (revision P).</b>", "Table 4z.", "Table 4aa.", "<td>P</td>",
                   "clay_tz_kraft"):
        assert marker in page


def assert_py_family_oracle(data):
    # Revision Q, synthetic two-layer clay, D = 1 m (Matlock static, OTC 1204):
    # sigma' integrates gamma' through the layers; the interface belongs to the
    # deeper layer; pu = min((3 su + sigma') D + J su z, 9 su D); y50 = 2.5 eps50 D.
    fam = data["py_family"]
    layers = fam["inputs"]["layers"]
    assert [x["top_m"] for x in layers] == [0.0, 5.0]
    assert fam["layer_indices"] == [0, 1, 1, 1]
    assert fam["depths_m"] == [2.0, 5.0, 10.0, 15.0]
    stresses = [2 * 6.0, 5 * 6.0, 5 * 6.0 + 5 * 8.0, 5 * 6.0 + 10 * 8.0]
    su = [20.0, 40.0, 40.0, 40.0]
    y50 = [2.5 * 0.02, 2.5 * 0.01, 2.5 * 0.01, 2.5 * 0.01]
    for z, s, c, y5, row in zip(fam["depths_m"], stresses, su, y50, fam["resistances_kn_m"]):
        pu = min((3 * c + s) * 1.0 + 0.5 * c * z, 9 * c * 1.0)
        want = [min(0.5 * (y / y5) ** (1 / 3), 1.0) * pu for y in fam["inputs"]["displacements_m"]]
        assert row == pytest.approx(want, rel=1e-12, abs=0)
    assert fam["resistances_kn_m"][0][2] == pytest.approx(46.0, rel=1e-12)  # y = 0.05 m = y50
    assert fam["resistances_kn_m"][2][-1] == pytest.approx(360.0, rel=1e-12)
    for key, text in fam["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_py_family_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_py_family_oracle(data)


def test_api_replay_py_family_matches_hand_values():
    assert_py_family_oracle(builder().calculate())


def test_wrong_py_family_value_fails_oracle():
    data = builder().calculate()
    data["py_family"]["resistances_kn_m"][1][1] *= 1.001
    with pytest.raises(AssertionError):
        assert_py_family_oracle(data)


def test_report_records_revision_q_and_f34():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F34, fixed (revision Q).</b>", "Table 4ab.", "Table 4ac.", "<td>Q</td>",
                   "assemble_py_family"):
        assert marker in page


def assert_liquefaction_oracle(data):
    """Check the three-layer report with finite real inputs and positive ratios."""
    # Revision R, synthetic three layers, a_max 0.25 g, Mw 7.0 (Seed-Idriss as held,
    # Youd et al. 2001): rd by depth branch, CSR = 0.65 a sv/sv' rd,
    # CRR7.5 = 1/(34-N) + N/135 + 50/(10N+45)^2 - 1/200 (cap 2.0 at N >= 30),
    # MSF = 10^2.24 / Mw^2.56 (#9689), FS = CRR / CSR x MSF.
    lq = data["liquefaction"]
    s = lq["inputs"]
    rd_hand = {6.0: 1 - 0.00765 * 6, 12.0: 1.174 - 0.0267 * 12, 25.0: 0.744 - 0.008 * 25}
    for rows in (s["layers"], lq["layers"]):
        assert [validate.non_negative("depth_m", row["depth_m"]) for row in rows] == list(rd_hand)
    assert validate.non_negative("governing_depth_m", lq["governing_depth_m"]) == 6.0
    assert lq["refusals"].keys() == {
        "magnitude True", "magnitude NaN", "N1_60cs 10**400", "sigma_v_eff_kpa inf",
        "depth_m '6'", "required_factor_of_safety NaN", "layers {'a': 1}",
        "layer without sigma_v_kpa",
    }
    for key, text in lq["refusals"].items():
        assert text.startswith("ValueError: "), key

    msf = 10**2.24 / validate.positive("magnitude", s["magnitude"]) ** 2.56
    close(validate.positive("msf", lq["msf"]), msf)
    pga = validate.positive("pga_g", s["pga_g"])
    required = validate.positive("required_factor_of_safety", s["required_factor_of_safety"])
    failures = []
    for rd, given, got in zip(rd_hand.values(), s["layers"], lq["layers"], strict=True):
        n = validate.non_negative("N1_60cs", given["N1_60cs"])
        total = validate.positive("sigma_v_kpa", given["sigma_v_kpa"])
        effective = validate.positive("sigma_v_eff_kpa", given["sigma_v_eff_kpa"])
        csr = 0.65 * pga * total / effective * rd
        crr = 2.0 if n >= 30 else 1 / (34 - n) + n / 135 + 50 / (10 * n + 45) ** 2 - 0.005
        fs = crr / csr * msf
        for key, expected in (("rd", rd), ("csr", csr), ("crr75", crr), ("crr", crr),
                              ("msf", msf), ("factor_of_safety", fs)):
            close(validate.positive(key, got[key]), expected)
        # Reproduce the minimum check independently of the production comparator.
        fails = n < 30 and fs < required and not math.isclose(fs, required, rel_tol=1e-9, abs_tol=0.0)
        assert got["liquefies"] is fails
        failures.append(fails)
    close(validate.positive("governing_factor_of_safety", lq["governing_factor_of_safety"]),
          0.783580195606331)
    assert lq["screening_status"] == ("fail" if any(failures) else "pass")


def test_committed_liquefaction_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_liquefaction_oracle(data)


def test_api_replay_liquefaction_matches_hand_values():
    assert_liquefaction_oracle(builder().calculate())


def test_wrong_liquefaction_value_fails_oracle():
    data = builder().calculate()
    data["liquefaction"]["layers"][1]["csr"] *= 1.001
    with pytest.raises(AssertionError):
        assert_liquefaction_oracle(data)


@pytest.mark.parametrize("side", ["inputs", "results"])
@pytest.mark.parametrize("indices", [(), (0, 1), (0, 1, 2, 2), (0, 1, 1)])
def test_liquefaction_oracle_requires_exact_depths(side, indices):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    lq = data["liquefaction"]
    table = lq["inputs"] if side == "inputs" else lq
    table["layers"] = [table["layers"][i] for i in indices]
    with pytest.raises(AssertionError):
        assert_liquefaction_oracle(data)


@pytest.mark.parametrize("field, value", [("governing_depth_m", 25), ("refusals", {})])
def test_liquefaction_oracle_requires_governing_depth_and_refusals(field, value):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["liquefaction"][field] = value
    with pytest.raises(AssertionError):
        assert_liquefaction_oracle(data)


def test_liquefaction_oracle_checks_refusal_names():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    refusals = data["liquefaction"]["refusals"]
    refusals["unrelated case"] = refusals.pop("magnitude True")
    with pytest.raises(AssertionError):
        assert_liquefaction_oracle(data)


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, float("nan"),
                                 np.timedelta64(1, "ns"), None, 1 + 0j, "bad"])
def test_liquefaction_oracle_refuses_invalid_requirement(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["liquefaction"]["inputs"]["required_factor_of_safety"] = bad
    with pytest.raises((TypeError, ValueError)):
        assert_liquefaction_oracle(data)


@pytest.mark.parametrize("required, status", [(0.7835801960, "pass"), (0.7835801968, "fail")])
def test_liquefaction_oracle_uses_relative_tolerance(required, status):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    inputs = data["liquefaction"]["inputs"]
    inputs["required_factor_of_safety"] = required
    case = builder().liquefaction_case({"liquefaction": inputs})
    assert case["governing_factor_of_safety"] < required
    assert case["screening_status"] == status
    assert_liquefaction_oracle({"liquefaction": case})


def test_report_explains_liquefaction_api_and_pass_rule():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split("<h3>Liquefaction triggering (revision R)</h3>")[1].split("</p>")[0]
    assert "five public functions" in section and "four scalar" in section
    assert "1e-9 relative tolerance" in section
    assert "common/limits.py" in section


def test_rendered_liquefaction_edges_from_saved_json():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    page = builder().render(data)
    assert "9.15 m the two forms give 0.9300025 and 0.929695" in page
    assert "(0.9300025, 0.5599000, 0.5040000)" in page


def test_rendered_msf_uses_unrounded_power():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"MSF = 10<sup>2.24</sup> / 7<sup>2.56</sup> = {10**2.24 / 7**2.56:.6f}" in page


def test_f35_history_records_positive_infinity_cap():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    history = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revision = next(row for row in history if row["revision"] == "R")
    assert "CRR 2.0 for positive infinite N" in revision["change"]
    assert "CRR 2.0 for positive infinite N" in page.split("<b>F35, fixed")[1].split("</li>")[0]


def test_f36_source_is_cited():
    # #9689: Youd et al. (2001) Eq. 24 read from the Caltrans manual (January 2020).
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "MSF = 10<sup>2.24</sup> / M<sub>w</sub><sup>2.56</sup>, Youd et al. (2001) Eq. 24" in page
    assert "Liquefaction Evaluation (January 2020), Appendix B, Step 7" in page


def test_report_records_revision_r_f35_and_f36_fixed_in_ah():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F35, fixed (revision R).</b>", "<b>F36, fixed (revision AH, #9689).</b>",
                   "Table 4ad.", "Table 4ae.", "<td>R</td>", "assess_liquefaction"):
        assert marker in page


def assert_gravity_anchor_oracle(data):
    # Revision S, synthetic deadweight anchor (not a site or a published case):
    # W' = (m - rho_w V) g; line T at theta: H = T cos theta, V = T sin theta;
    # drained H_f = (W' - V) tan phi', K_p = tan^2(45 + phi'/2), K_rd = K_p - 1/K_p,
    # H_s = 1/2 K_rd gamma' D^2 B; undrained H_u = s_u A', Q_u = s_u N_c K_c A'.
    ga = data["gravity_anchor"]
    s = ga["inputs"]
    w = (s["mass_t"] - s["water_density_t_m3"] * s["volume_m3"]) * s["gravity_m_s2"]
    th = math.radians(s["line_angle_deg"])
    h, v = s["line_tension_kn"] * math.cos(th), s["line_tension_kn"] * math.sin(th)
    phi = math.radians(s["phi_deg"])
    kp = math.tan(math.pi / 4 + phi / 2) ** 2
    krd = kp - 1 / kp
    hf = (w - v) * math.tan(phi)
    hs = 0.5 * krd * s["gamma_eff_kn_m3"] * s["front_depth_m"] ** 2 * s["width_m"]
    hu = s["su_kpa"] * s["effective_area_m2"]
    qu = s["su_kpa"] * s["bearing_factor"] * s["correction_factor"] * s["effective_area_m2"]
    for key, expected in (("submerged_weight_kn", w), ("horizontal_kn", h), ("uplift_kn", v),
                          ("passive_coefficient", kp), ("reaction_factor", krd),
                          ("base_friction_kn", hf), ("front_resistance_kn", hs),
                          ("drained_factor_of_safety", (hf + hs) / h),
                          ("undrained_sliding_kn", hu), ("undrained_factor_of_safety", hu / h),
                          ("undrained_bearing_kn", qu)):
        assert ga[key] == pytest.approx(expected, rel=1e-12), key
    assert ga["submerged_weight_kn"] == pytest.approx(1458.739, abs=5e-4)
    assert ga["drained_factor_of_safety"] == pytest.approx(1.730, abs=5e-4)
    assert ga["undrained_factor_of_safety"] == pytest.approx(0.508, abs=5e-4)
    for key, text in ga["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_gravity_anchor_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_gravity_anchor_oracle(data)


def test_api_replay_gravity_anchor_matches_hand_values():
    assert_gravity_anchor_oracle(builder().calculate())


def test_gravity_anchor_zero_friction_angle():
    module = builder()
    case = dict(module.INPUTS["gravity_anchor"], phi_deg=0.0)
    result = module.gravity_anchor_case({"gravity_anchor": case})
    # tan²(45°) = 1, so passive and active pressure cancel.
    assert result["passive_coefficient"] == 1.0
    assert result["reaction_factor"] == result["base_friction_kn"] == 0.0
    assert result["front_resistance_kn"] == result["drained_factor_of_safety"] == 0.0


def test_wrong_gravity_anchor_value_fails_oracle():
    data = builder().calculate()
    data["gravity_anchor"]["base_friction_kn"] *= 1.001
    with pytest.raises(AssertionError):
        assert_gravity_anchor_oracle(data)


def test_report_records_revision_s_and_f37():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F37, fixed (revision S).</b>", "Table 4af.", "Table 4ag.", "<td>S</td>",
                   "gravity_anchor_sliding"):
        assert marker in page


def assert_anchors_oracle(data):
    # Revision T. Drag anchor, NAVFAC SP-2209-OCN Eq. 7-2 and Table 7.5-1:
    # H = m W^b in kips. Suction caisson (synthetic): plug uplift
    # alpha su pi D L + Nc su pi/4 D^2; wall pull-out
    # alpha su pi (D + Di) L + Nc su pi/4 (D^2 - Di^2), Di = D - 2t; lower governs.
    an = data["anchors"]
    s = an["inputs"]
    kip = 4.4482216152605
    w = s["drag_weight_kips"]
    for soil, (m, b) in (("soft_clay", (22.7, 0.92)), ("stiff_clay", (24.1, 0.94))):
        assert an["drag"][soil]["holding_capacity_kn"] == pytest.approx(m * w**b * kip, rel=1e-12), soil
    d, l, su = s["diameter_m"], s["length_m"], s["su_kpa"]
    al, nc, t = s["alpha"], s["nc"], s["wall_thickness_m"]
    di = d - 2 * t
    plug = al * su * math.pi * d * l + nc * su * math.pi / 4 * d**2
    wall = al * su * math.pi * (d + di) * l + nc * su * math.pi / 4 * (d**2 - di**2)
    sc = an["suction"]
    assert sc["plug_uplift_capacity_kn"] == pytest.approx(plug, rel=1e-12)
    assert sc["wall_pullout_capacity_kn"] == pytest.approx(wall, rel=1e-12)
    assert sc["total_capacity_kn"] == pytest.approx(min(plug, wall), rel=1e-12)
    assert sc["governing_mechanism"] == ("plug_uplift" if plug <= wall else "wall_pullout")
    assert an["fos"]["actual_fos"] == pytest.approx(min(plug, wall) / s["demand_kn"], rel=1e-12)
    assert an["drag"]["soft_clay"]["holding_capacity_kn"] == pytest.approx(839.870, abs=5e-4)
    assert sc["total_capacity_kn"] == pytest.approx(2081.795, abs=5e-4)
    for key, text in an["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_anchors_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_anchors_oracle(data)


def test_api_replay_anchors_match_hand_values():
    assert_anchors_oracle(builder().calculate())


def test_wrong_anchor_value_fails_oracle():
    data = builder().calculate()
    data["anchors"]["suction"]["wall_pullout_capacity_kn"] *= 1.001
    with pytest.raises(AssertionError):
        assert_anchors_oracle(data)


def test_report_records_revision_t_and_f38():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F38, fixed (revision T).</b>", "Table 4ah.", "Table 4ai.", "<td>T</td>",
                   "suction_anchor_capacity"):
        assert marker in page


def assert_tabulated_py_oracle(data):
    # Revision U. tabulated_py: y_i = y_ref r_yi, p_i = p_ref r_pi, then linear
    # interpolation between knots, odd reflection and a constant tail.
    tp = data["tabulated_py"]
    s = tp["inputs"]
    y = [s["reference_displacement_m"] * r for r in s["displacement_ratios"]]
    p = [s["reference_resistance_kn_m"] * r for r in s["resistance_ratios"]]
    assert tp["displacements_m"] == pytest.approx(y, rel=1e-12)
    assert tp["resistances_kn_m"] == pytest.approx(p, rel=1e-12)

    def hand(x):
        a = abs(x)
        if a >= y[-1]:
            v = p[-1]
        else:
            k = max(j for j in range(len(y)) if y[j] <= a)
            v = p[k] + (p[k + 1] - p[k]) * (a - y[k]) / (y[k + 1] - y[k])
        return math.copysign(v, x) if x else 0.0

    for row in tp["evaluations"]:
        assert row["resistance_kn_m"] == pytest.approx(hand(row["displacement_m"]), rel=1e-12, abs=1e-12)
    values = {row["displacement_m"]: row["resistance_kn_m"] for row in tp["evaluations"]}
    assert values[0.1] == pytest.approx(122.0, rel=1e-12)
    assert values[-0.1] == pytest.approx(-122.0, rel=1e-12)
    assert values[1.0] == pytest.approx(120.0, rel=1e-12)
    for key, text in tp["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_tabulated_py_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_tabulated_py_oracle(data)


def test_api_replay_tabulated_py_match_hand_values():
    assert_tabulated_py_oracle(builder().calculate())


def test_wrong_tabulated_py_value_fails_oracle():
    data = builder().calculate()
    data["tabulated_py"]["evaluations"][2]["resistance_kn_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_tabulated_py_oracle(data)


def test_report_records_revision_u_and_f39_f40():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F39, fixed (revision U).</b>", "<b>F40, fixed (revision U).</b>", "Table 4aj.",
                   "Table 4ak.", "<td>U</td>", "tabulated_py_curve"):
        assert marker in page


def assert_tabulated_py_curves_oracle(data):
    # Revision V. tabulated_py_curves: F = F0 + (y - y0)(F1 - F0)/(y1 - y0) on a
    # force table; p = F / (D L); p(z) linear in depth; F(+-y) = +-p D L (1 + s).
    tc = data["tabulated_py_curves"]
    s = tc["inputs"]

    def lerp(x, xs, vs):
        k = max(j for j in range(len(xs) - 1) if xs[j] <= x)
        return vs[k] + (vs[k + 1] - vs[k]) * (x - xs[k]) / (xs[k + 1] - xs[k])

    f = s["force_curve"]
    for row in tc["force_evaluations"]:
        hand = lerp(row["displacement_m"], f["displacement_m"], f["force_n"])
        assert row["force_n"] == pytest.approx(hand, rel=1e-12)
    forces = {row["displacement_m"]: row["force_n"] for row in tc["force_evaluations"]}
    assert forces[0.03] == pytest.approx(4000.0, rel=1e-12)
    assert forces[0.125] == pytest.approx(5500.0, rel=1e-12)
    area = s["diameter_m"] * s["tributary_length_m"]
    assert tc["pressure_from_force_pa"] == pytest.approx(forces[0.03] / area, rel=1e-12)
    assert tc["pressure_from_force_pa"] == pytest.approx(2000.0, rel=1e-12)
    assert tc["force_from_line_resistance_n"] == pytest.approx(
        s["line_resistance_n_per_m"] * s["integration_length_m"], rel=1e-12)
    q = s["quantum_n"]
    assert tc["rounded_force_n"] == pytest.approx(math.ceil(s["force_to_round_n"] / q) * q, rel=1e-12)
    a, b = s["pressure_curves"]
    z = s["depth_m"]
    w = (z - a["depth_m"]) / (b["depth_m"] - a["depth_m"])
    mid = [pa + w * (pb - pa) for pa, pb in zip(a["pressure_pa"], b["pressure_pa"])]
    assert tc["depth_pressure_pa"] == pytest.approx(mid, rel=1e-12)
    assert tc["depth_pressure_pa"] == pytest.approx([0.0, 3400.0, 2800.0], rel=1e-12)
    factor = area * (1 + s["sensitivity_ratio"])
    positive = [(y, p * factor) for y, p in zip(a["displacement_m"][1:], mid[1:])]
    hand = [(-y, -fv) for y, fv in reversed(positive)] + [(0.0, 0.0)] + positive
    got = [(p["displacement_m"], p["force_n"]) for p in tc["springs"]]
    assert len(got) == len(hand)
    for (gy, gf), (hy, hf) in zip(got, hand):
        assert gy == pytest.approx(hy, rel=1e-12)
        assert gf == pytest.approx(hf, rel=1e-12)
    assert got[-2][1] == pytest.approx(8500.0, rel=1e-12)
    assert got[-1][1] == pytest.approx(7000.0, rel=1e-12)
    for key, text in tc["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_tabulated_py_curves_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_tabulated_py_curves_oracle(data)


def test_api_replay_tabulated_py_curves_match_hand_values():
    assert_tabulated_py_curves_oracle(builder().calculate())


def test_wrong_tabulated_py_curves_value_fails_oracle():
    data = builder().calculate()
    data["tabulated_py_curves"]["springs"][-1]["force_n"] *= 1.001
    with pytest.raises(AssertionError):
        assert_tabulated_py_curves_oracle(data)


def test_report_records_revision_v_and_f41_f42():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F41, fixed (revision V).</b>", "<b>F42, fixed (revision V).</b>", "Table 4am.",
                   "Table 4an.", "Table 4ao.", "<td>V</td>", "symmetric_spring_points"):
        assert marker in page


def assert_lateral_soil_springs_oracle(data):
    # Revision W. lateral_soil_springs: clay F = (p/pu) pu D h at y = r yc with
    # p/pu = 0.5 r^(1/3) (cyclic: capped at 0.72, softened to 0.72 z/XR between
    # r = 3 and 15); sand F = h A pu tanh(k z y / (A pu)); tail F_last x factor.
    ls = data["lateral_soil_springs"]
    c = ls["inputs"]["clay"]
    yc = 2.5 * c["strain_at_half_strength_one"] * c["diameter_m"]
    pu = min(3 * c["undrained_strength_pa"] + c["effective_unit_weight_n_per_m3"] * c["depth_m"]
             + c["empirical_j_one"] * c["undrained_strength_pa"] * c["depth_m"] / c["diameter_m"],
             9 * c["undrained_strength_pa"])
    assert pu == pytest.approx(150000.0, rel=1e-12)
    assert ls["clay_ultimate_pressure_pa"] == pytest.approx(pu, rel=1e-12)
    xr = max(6 * c["diameter_m"] * c["undrained_strength_pa"]
             / (c["effective_unit_weight_n_per_m3"] * c["diameter_m"]
                + c["empirical_j_one"] * c["undrained_strength_pa"]), 2.5 * c["diameter_m"])
    assert ls["clay_transition_depth_m"] == pytest.approx(xr, rel=1e-12)
    scale = pu * c["diameter_m"] * ls["inputs"]["tributary_length_m"]

    def mirrored(positive):
        return [(-y, -f) for y, f in reversed(positive)] + [(0.0, 0.0)] + positive

    def same(got, hand):
        assert len(got) == len(hand)
        for (gy, gf), (hy, hf) in zip(got, hand):
            assert gy == pytest.approx(hy, rel=1e-12, abs=1e-15)
            assert gf == pytest.approx(hf, rel=1e-12, abs=1e-9)

    def pts(curve):
        return [(p["displacement_m"], p["force_n"]) for p in curve]

    st = ls["inputs"]["clay_static"]
    pos = [(yc * r, scale * 0.5 * r ** (1 / 3)) for r in st["ratios"]]
    pos.append((st["tail_displacement_m"], pos[-1][1] * st["tail_factor_one"]))
    same(pts(ls["clay_static"]), mirrored(pos))
    assert pts(ls["clay_static"])[-2][1] == pytest.approx(300000.0, rel=1e-12)
    cy = ls["inputs"]["clay_cyclic"]
    dr = min(1.0, c["depth_m"] / xr)
    fr = [min(0.5 * r ** (1 / 3), 0.72) if r <= 3 else 0.72 * (1 - (1 - dr) * min((r - 3) / 12, 1))
          for r in cy["ratios"]]
    pos = [(yc * r, scale * f) for r, f in zip(cy["ratios"], fr)]
    pos.append((cy["tail_displacement_m"], pos[-1][1] * cy["tail_factor_one"]))
    same(pts(ls["clay_cyclic"]), mirrored(pos))
    assert [f for _, f in pos[:5]] == pytest.approx([150000.0, 216000.0, 189000.0, 162000.0, 162000.0],
                                                    rel=1e-12)
    s = ls["inputs"]["sand"]
    pu_s = min((s["c1_one"] * s["depth_m"] + s["c2_one"] * s["diameter_m"])
               * s["effective_unit_weight_n_per_m3"] * s["depth_m"],
               s["c3_one"] * s["diameter_m"] * s["effective_unit_weight_n_per_m3"] * s["depth_m"])
    a_pu = max(3 - 0.8 * s["depth_m"] / s["diameter_m"], 0.9) * pu_s
    assert a_pu == pytest.approx(143000.0, rel=1e-12)
    kz = s["subgrade_modulus_n_per_m3"] * s["depth_m"]
    sc = ls["inputs"]["sand_curve"]
    y_t = a_pu * math.atanh(sc["target_resistance_fraction_one"]) / kz
    h = ls["inputs"]["tributary_length_m"]
    pos = [(y_t * f, h * a_pu * math.tanh(kz * y_t * f / a_pu)) for f in sc["fractions"]]
    pos.append((sc["tail_displacement_m"], pos[-1][1] * sc["tail_factor_one"]))
    same(pts(ls["sand_static"]), mirrored(pos))
    assert pos[1][1] == pytest.approx(257400.0, rel=1e-12)
    assert ls["fraction_at_ratio_27"] == pytest.approx(1.5, rel=1e-15)
    for key, text in ls["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_lateral_soil_springs_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_lateral_soil_springs_oracle(data)


def test_api_replay_lateral_soil_springs_match_hand_values():
    assert_lateral_soil_springs_oracle(builder().calculate())


def test_wrong_lateral_soil_springs_value_fails_oracle():
    data = builder().calculate()
    data["lateral_soil_springs"]["clay_cyclic"][-3]["force_n"] *= 1.001
    with pytest.raises(AssertionError):
        assert_lateral_soil_springs_oracle(data)


def test_report_records_revision_w_and_f43_to_f45():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F43, fixed (revision W).</b>", "<b>F44, fixed (revision W).</b>",
                   "<b>F45, fixed (revision W).</b>", "Table 4ap.", "Table 4aq.", "Table 4ar.",
                   "Table 4as.", "<td>W</td>", "sand_spring_curve"):
        assert marker in page


def assert_lateral_soil_response_oracle(data):
    # Revision X. sand_coefficients_one: C = a0 + a1 phi + a2 phi^2 + a3 phi^3 with
    # synthetic C1 (1, 0, 0, 0), C2 (2, 0.1, 0, 0), C3 (10, 0, 0.01, 0.001) on 20-40 deg.
    # linear_property_at_depth: v0 + (z - z0)(v1 - v0)/(z1 - z0).
    lx = data["lateral_soil_response"]
    for phi, row in zip((20.0, 30.0, 40.0), lx["coefficients"]):
        assert row["friction_angle_deg"] == phi
        assert row["c1_one"] == pytest.approx(1.0, rel=1e-15)
        assert row["c2_one"] == pytest.approx(2 + 0.1 * phi, rel=1e-15)
        assert row["c3_one"] == pytest.approx(10 + 0.01 * phi ** 2 + 0.001 * phi ** 3, rel=1e-15)
    assert [r["c3_one"] for r in lx["coefficients"]] == pytest.approx([22.0, 46.0, 90.0], rel=1e-15)
    for row in lx["interpolations"]:
        z = row["depth_m"]
        assert row["value_si"] == pytest.approx(1000 + z * 200, rel=1e-15, abs=1e-9)
    assert [r["depth_m"] for r in lx["interpolations"]] == [0.0, 5.0, 10.0, 12.0]
    assert lx["falling_at_15_m"] == 0.0
    assert lx["gamma_at_2_m"] == pytest.approx(9400.0, rel=1e-15)
    # (C1 z + C2 D) gamma' z = (2 + 5) x 9400 x 2 against C3 D gamma' z = 46 x 9400 x 2.
    assert lx["sand_ultimate_n_per_m"] == pytest.approx(131600.0, rel=1e-15)
    assert len(lx["refusals"]) >= 8
    for key, text in lx["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_lateral_soil_response_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_lateral_soil_response_oracle(data)


def test_api_replay_lateral_soil_response_match_hand_values():
    assert_lateral_soil_response_oracle(builder().calculate())


def test_wrong_lateral_soil_response_value_fails_oracle():
    data = builder().calculate()
    data["lateral_soil_response"]["coefficients"][1]["c3_one"] *= 1.001
    with pytest.raises(AssertionError):
        assert_lateral_soil_response_oracle(data)


def test_report_records_revision_x_and_f46_to_f48():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F46, fixed (revision X).</b>", "<b>F47, fixed (revision X).</b>",
                   "<b>F48, fixed (revision X).</b>", "Table 4at.", "Table 4au.", "Table 4av.",
                   "<td>X</td>", "sand_coefficients_one", "linear_property_at_depth"):
        assert marker in page


def assert_slope_profile_oracle(data):
    # Revision Y. validate_profile on the synthetic profile of
    # docs/examples/slope-profile-preflight.md: canonical names, defaults and the
    # layer gaps at the ground vertices, 10 - (-2) = 12 m at x 0 and 10 m, 0 - (-2) = 2 m
    # at x 20 and 40 m; the lower layer is -2 - (-10) = 8 m thick.
    sp = data["slope_profile"]
    upper, lower = sp["layers"]
    assert upper["unit_weight_kn_m3"] == 18.0 and upper["su_kpa"] == 5.0
    assert upper["su_gradient_kpa_per_m"] == 1.5 and upper["reference_elevation_m"] == 10.0
    assert "gamma_kn_m3" not in upper and "Su_kpa" not in upper
    assert lower["c_kpa"] == 2.0 and lower["phi_deg"] == 30.0
    assert sp["seismic_coefficient"] == 0.0
    assert sp["upper_thickness_at_vertices_m"] == [12.0, 12.0, 2.0, 2.0]
    assert sp["lower_thickness_m"] == 8.0
    assert len(sp["refusals"]) >= 6
    for key, text in sp["refusals"].items():
        assert text.startswith("ValueError: "), key
    assert sp["numpy_int_bottom_m"] == -10.0


def test_committed_slope_profile_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_slope_profile_oracle(data)


def test_api_replay_slope_profile_match_hand_values():
    assert_slope_profile_oracle(builder().calculate())


def test_wrong_slope_profile_value_fails_oracle():
    data = builder().calculate()
    data["slope_profile"]["lower_thickness_m"] = 7.0
    with pytest.raises(AssertionError):
        assert_slope_profile_oracle(data)


def test_report_records_revision_y_and_f49_to_f51():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F49, fixed (revision Y).</b>", "<b>F50, fixed (revision Y).</b>",
                   "<b>F51, fixed (revision Y).</b>", "Table 4aw.", "Table 4ax.",
                   "<td>Y</td>", "validate_profile"):
        assert marker in page


def test_anchor_table_limits_hard_group_and_qualifies_source():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split("<h3>Drag anchors and suction caissons")[1].split("Table 4ah.")[0]
    assert "Eq. 7-2 and Table 7.5-1" in section and "assumed" in section
    assert "The hard group (assumed: sand or very stiff to hard clay)" in section
    assert "The hard group covers" not in section
    assert "hard group (API key stiff_clay) [kN]</td><td>933.692" in section


def assert_spudcan_oracle(data):
    """Revision AB: Hu (2015) Eq. 5 at zero sand thickness and the circular-plate sand pressure."""
    sp = data["spudcan"]
    assert sp["clay_kpa"] == pytest.approx(6.34 * 20.0 + 0.56 * 1.5 * 10.0, rel=1e-12)
    assert sp["clay_kpa"] == pytest.approx(135.2, rel=1e-12)
    assert sp["uniform_clay_kpa"] == pytest.approx(126.8, rel=1e-12)
    assert sp["sand_nq"] == pytest.approx(18.401122, rel=1e-7)
    assert sp["sand_ngamma"] == pytest.approx(15.069814, rel=1e-7)
    assert sp["sand_kpa"] == pytest.approx(1611.3651, rel=1e-7)
    for key in ("clay su 10**400", "clay diameter 10**400", "sand unit weight 10**400"):
        assert sp["refusals"][key].startswith("ValueError"), key


def test_committed_spudcan_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_spudcan_oracle(data)


def test_api_replay_spudcan_match_hand_values():
    assert_spudcan_oracle(builder().calculate())


def assert_mudmat_oracle(data):
    """Revision AC: undrained and drained mudmat bearing and the sizing grid, by hand."""
    mm = data["mudmat"]
    und = mm["undrained"]
    # B' = 4 - 2 x 250 / 500 = 3 m, A' = 3 x 6 = 18 m2, sc = 1 + 0.2 x 3 / 6, dc = 1.
    ic = 0.5 + 0.5 * math.sqrt(1.0 - 60.0 / (18.0 * 10.0))
    assert und["effective_width_m"] == pytest.approx(3.0, rel=1e-12)
    assert und["effective_area_m2"] == pytest.approx(18.0, rel=1e-12)
    assert und["shape_factors"]["sc"] == pytest.approx(1.1, rel=1e-12)
    assert und["inclination_factors"]["ic"] == pytest.approx(ic, rel=1e-12)
    assert und["q_ult_kpa"] == pytest.approx(10.0 * (2.0 + math.pi) * 1.1 * ic, rel=1e-12)
    assert und["q_ult_kpa"] == pytest.approx(51.36827, rel=1e-6)
    assert und["vertical_capacity_kn"] == pytest.approx(924.62886, rel=1e-6)
    assert und["sliding_capacity_kn"] == pytest.approx(180.0, rel=1e-12)
    dr = mm["drained"]
    phi = math.radians(30.0)
    tan_phi = math.tan(phi)
    nq = math.exp(math.pi * tan_phi) * math.tan(math.pi / 4 + phi / 2) ** 2
    sq = 1.0 + (4.0 / 6.0) * tan_phi
    sgamma = 1.0 - 0.4 * 4.0 / 6.0
    dq = 1.0 + 2.0 * tan_phi * (1.0 - math.sin(phi)) ** 2 * 0.25
    q_q = 8.0 * 1.0 * nq * sq * dq
    q_g = 0.5 * 8.0 * 4.0 * 1.5 * (nq - 1.0) * tan_phi * sgamma
    assert dr["Nq"] == pytest.approx(18.401122, rel=1e-7)
    assert dr["depth_factors"]["dq"] == pytest.approx(dq, rel=1e-12)
    assert dr["q_ult_kpa"] == pytest.approx(q_q + q_g, rel=1e-12)
    assert dr["q_ult_kpa"] == pytest.approx(395.40192, rel=1e-6)
    assert dr["vertical_capacity_kn"] == pytest.approx(24.0 * (q_q + q_g), rel=1e-12)
    assert dr["sliding_capacity_kn"] == pytest.approx(800.0 * tan_phi, rel=1e-12)
    rows = mm["sizing"]["evaluations"]
    assert [row["width_b_m"] for row in rows] == [2.0, 3.0, 4.0]
    for row in rows:
        b = row["width_b_m"]
        area = b * 1.5 * b
        mobilised = min(60.0 / (area * 10.0), 1.0)
        q = 10.0 * (2.0 + math.pi) * (1.0 + 0.2 / 1.5) * (0.5 + 0.5 * math.sqrt(1.0 - mobilised))
        assert row["q_ult_kpa"] == pytest.approx(q, rel=1e-12)
        assert row["allowable_vertical_kn"] == pytest.approx(q * area / 2.0, rel=1e-12)
        assert row["allowable_sliding_kn"] == pytest.approx(10.0 * area / 2.0, rel=1e-12)
    assert [(r["bearing_pass"], r["sliding_pass"]) for r in rows] == [
        (False, False), (False, True), (True, True)]
    assert mm["sizing"]["status"] == "SELECTED"
    assert mm["sizing"]["selected_width_m"] == 4.0
    for key, value in mm["refusals"].items():
        assert value.startswith("ValueError"), key


def test_committed_mudmat_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_mudmat_oracle(data)


def test_api_replay_mudmat_match_hand_values():
    assert_mudmat_oracle(builder().calculate())


def test_report_page_has_revision_ac_mudmat_section():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("Mudmat bearing and sizing (revision AC)", "Table 4az.", "Table 4ba.",
                   "<td>AC</td>"):
        assert marker in page


def assert_gravity_base_oracle(data):
    """Revision AD: gravity_base by hand; it reuses the revision AC mudmat equation."""
    gb = data["gravity_base"]
    rect = gb["rectangle"]
    # Same base, soil and loads as the revision AC undrained mudmat: e = 0.5 m, B' = 3 m.
    ic = 0.5 + 0.5 * math.sqrt(1.0 - 60.0 / (18.0 * 10.0))
    capacity = 10.0 * (2.0 + math.pi) * 1.1 * ic * 18.0
    assert rect["eccentricity_m"] == pytest.approx(0.5, rel=1e-12)
    assert rect["effective_area_ratio"] == pytest.approx(18.0 / 24.0, rel=1e-12)
    assert rect["bearing_capacity_kn"] == pytest.approx(capacity, rel=1e-12)
    assert rect["bearing_capacity_kn"] == pytest.approx(924.62886, rel=1e-6)
    assert rect["bearing_ratio"] == pytest.approx(capacity / 500.0, rel=1e-12)
    assert rect["sliding_ratio"] == pytest.approx(180.0 / 60.0, rel=1e-12)
    assert rect["overturning_ratio"] == pytest.approx(500.0 * 2.0 / 250.0, rel=1e-12)
    assert (rect["bearing_pass"], rect["sliding_pass"], rect["overturning_pass"]) == (
        False, True, True)
    circ = gb["circle"]
    # D 6 m, e = 300 / 500 = 0.6 m: A' = 2 (9 acos 0.2 - 0.6 sqrt 8.64), b/l = 2.4 / sqrt 8.64.
    area = 2.0 * (9.0 * math.acos(0.2) - 0.6 * math.sqrt(8.64))
    ratio = 2.4 / math.sqrt(8.64)
    length = math.sqrt(area / ratio)
    assert ratio == pytest.approx(math.sqrt(2.0 / 3.0), rel=1e-12)
    assert circ["effective_area_m2"] == pytest.approx(area, rel=1e-12)
    assert circ["effective_area_m2"] == pytest.approx(21.122626, rel=1e-7)
    assert circ["effective_length_m"] == pytest.approx(length, rel=1e-12)
    assert circ["effective_width_m"] == pytest.approx(length * ratio, rel=1e-12)
    q = 10.0 * (2.0 + math.pi) * (1.0 + 0.2 * ratio)
    assert circ["bearing_capacity_kn"] == pytest.approx(q * area, rel=1e-12)
    assert circ["bearing_capacity_kn"] == pytest.approx(1263.38888, rel=1e-7)
    assert circ["overturning_ratio"] == pytest.approx(500.0 * 3.0 / 300.0, rel=1e-12)
    assert circ["sliding_ratio"] is None  # no horizontal load: infinite, stored as None
    assert circ["passes"] is True
    out = gb["outside"]
    # e = 200 / 100 = 2 m reaches the edge of the 4 m base; restoring 100 x 2 = 200 kN m.
    assert (out["eccentricity_m"], out["overturning_ratio"]) == (2.0, 1.0)
    assert (out["bearing_pass"], out["sliding_pass"], out["overturning_pass"]) == (
        False, False, False)
    assert out["sliding_ratio"] == 0.0  # F53: no horizontal load, yet a failed sliding check
    rows = gb["sizing"]["rows"]
    assert [row["width_m"] for row in rows] == [4.0, 5.0, 6.0]
    # B 5 m, L 7.5 m: B' = 4 m, A' = 30 m2, sc = 1 + 0.2 x 4 / 7.5, H / (A' su) = 0.2.
    q5 = 10.0 * (2.0 + math.pi) * (1.0 + 0.2 * 4.0 / 7.5) * (0.5 + 0.5 * math.sqrt(0.8))
    assert rows[1]["bearing_ratio"] == pytest.approx(q5 * 30.0 / 500.0, rel=1e-12)
    assert [row["passes"] for row in rows] == [False, True, True]
    assert gb["sizing"]["selected_width_m"] == 5.0
    assert gb["sizing"]["embedment_refusal"].startswith("ValueError: embedment_m")


def test_committed_gravity_base_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_gravity_base_oracle(data)


def test_api_replay_gravity_base_match_hand_values():
    assert_gravity_base_oracle(builder().calculate())


def test_report_page_has_revision_ad_gravity_base_section():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("Gravity base (revision AD)", "Table 4bb.", "<td>AD</td>", "F53, open"):
        assert marker in page


def test_gross_circle_area_fails_gravity_base_oracle():
    # Using the gross circle, pi x 3^2 = 28.274 m2, instead of the lens must fail.
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["gravity_base"]["circle"]["effective_area_m2"] = math.pi * 9.0
    with pytest.raises(AssertionError):
        assert_gravity_base_oracle(data)


def test_friction_ratio_equation_source():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "R09 Eq. 2 for F<sub>r</sub> and Eqs. 5-7" in page


def test_f8_text_keeps_the_af_baseline_for_a_missing_sand_set():
    """Revision AG numbers only empty, incomplete or non-mapping sand_parameters.

    A sand layer with no parameter set was already numbered in revision AF
    (#9616), so the page, README and changes.json must not call it unnumbered.
    """
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    ag = next(row["change"] for row in changes if row["revision"] == "AG")
    assert "without usable parameters gave an unnumbered message" not in page
    assert "is named since revision AF" in page
    assert "a missing set was already named in AF" in ag
    assert "missing or incomplete" not in ag + readme
    assert "pile layer values in `axial_capacity`" in readme


def _hu_eq4_to_12_kpa(p, q):
    """Hu et al. (2015) Eqs. 4-12 transcribed from the paper, with q0 = 0 (peak at the surface)."""
    h_d = p["sand_thickness_m"] / p["diameter_m"]
    ir = p["relative_density"] * (p["log_crushing_strength_kpa"] - math.log(q)) - 1.0  # Eq. 10
    phi = math.radians(p["critical_state_friction_deg"] + 2.65 * ir)  # Eq. 11
    psi = math.radians(2.65 * ir / 0.8)  # Eq. 12
    tan_phi_star = math.sin(phi) * math.cos(psi) / (1.0 - math.sin(phi) * math.sin(psi))  # Eq. 9
    df = 0.642 * h_d ** -0.576  # Eq. 7, conical base over 7 deg
    e_star = 2.0 * (1.0 + df * (tan_phi_star / math.tan(psi) - 1.0))  # Eq. 6
    nc0 = 6.34 + 0.56 * p["clay_gradient_kpa_m"] * (
        p["diameter_m"] + 1.76 * p["sand_thickness_m"] * math.tan(psi)) / p["interface_su_kpa"]  # Eq. 5
    x = 1.76 * h_d * math.tan(psi)
    g = p["sand_submerged_weight_kn_m3"]
    return ((nc0 * p["interface_su_kpa"] + 0.12 * g * p["sand_thickness_m"]) * (1.0 + x) ** e_star
            + g * p["diameter_m"] / (2.0 * math.tan(psi) * (e_star + 1.0))
            * (1.0 - (1.0 - e_star * x) * (1.0 + x) ** e_star)), ir  # Eq. 4


def assert_spudcan_hu_oracle(data):
    """Revision AI: Hu et al. (2015) peak, clay branch and punch-through screen, Case history 1 inputs."""
    hu = data["spudcan_hu"]
    base = hu["inputs"]["profile"]
    assert [row["relative_density"] for row in hu["cases"]] == [0.35, 0.5, 0.65]
    area = math.pi * 18.0**2 / 4.0
    # Eqs. 13-14: Nc = 11 x 4/18 + 10.5 = 12.944444; q_clay(Hs) = 30 Nc + 0.9 x 4 x 7.1.
    nc = 11.0 * 4.0 / 18.0 + 10.5
    q_int = 30.0 * nc + 0.9 * 4.0 * 7.1
    assert q_int == pytest.approx(413.89333, rel=1e-7)
    for row in hu["cases"]:
        p = {**base, "relative_density": row["relative_density"]}
        q = row["peak_kpa"]
        fixed_point, ir = _hu_eq4_to_12_kpa(p, q)
        assert 0.0 < ir < 4.0
        assert fixed_point == pytest.approx(q, rel=1e-8)
        # The residual changes sign across the root, so q is the crossing, not a stall.
        assert _hu_eq4_to_12_kpa(p, q * 0.999)[0] > q * 0.999
        assert _hu_eq4_to_12_kpa(p, q * 1.001)[0] < q * 1.001
        assert row["interface_kpa"] == pytest.approx(q_int, rel=1e-12)
        assert row["screen"]["peak_load_kn"] == pytest.approx(q * area, rel=1e-12)
        assert row["screen"]["interface_load_kn"] == pytest.approx(q_int * area, rel=1e-12)
        assert row["screen"]["peak_depth_m"] == pytest.approx(0.48, rel=1e-12)
        assert row["screen"]["capacity_drop"] is (q > q_int)
    peaks_mn = [row["screen"]["peak_load_kn"] / 1000.0 for row in hu["cases"]]
    assert peaks_mn == pytest.approx([101.3115, 103.6972, 106.2129], abs=1e-4)
    # ID 0.50: the peak is below the interface clay load, so the screen finds no drop.
    assert hu["cases"][1]["screen"]["capacity_drop"] is False
    # ID 0.65: recovery 4 + (q_peak - q_int) / (Nc k); preload 112.2 MN reaches the peak.
    dense = hu["cases"][2]
    recovery = 4.0 + (dense["peak_kpa"] - q_int) / nc
    assert dense["screen"]["peak_recovery_depth_m"] == pytest.approx(recovery, rel=1e-12)
    assert dense["screen"]["preload_reaches_peak"] is True
    assert dense["screen"]["preload_equilibrium_depth_m"] == pytest.approx(
        4.0 + (112200.0 / area - q_int) / nc, rel=1e-12)
    # F54: the printed peak range 108.9-113.9 MN is not reproduced on the printed inputs.
    assert hu["published"]["peak_range_mn"] == [108.9, 113.9]
    assert peaks_mn[0] / 108.9 == pytest.approx(0.9303, abs=1e-4)
    assert peaks_mn[2] / 113.9 == pytest.approx(0.9325, abs=1e-4)


def test_committed_spudcan_hu_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_spudcan_hu_oracle(data)


def test_api_replay_spudcan_hu_match_hand_values():
    assert_spudcan_hu_oracle(builder().calculate())


def test_report_page_has_revision_ai_spudcan_hu_section():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("Spudcan sand-over-clay peak (revision AI)", "Table 4bc.", "<td>AI</td>",
                   "F54, open"):
        assert marker in page


def test_uncorrected_clay_nc_fails_spudcan_hu_oracle():
    # Eq. 5 (6.34) in place of Eq. 14 for the clay branch must fail the oracle.
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for row in data["spudcan_hu"]["cases"]:
        row["interface_kpa"] = 6.34 * 30.0 + 0.9 * 4.0 * 7.1
    with pytest.raises(AssertionError):
        assert_spudcan_hu_oracle(data)


def test_spudcan_hu_crushing_strength_sensitivity_stated_for_f54():
    # F54 states that Q 10 -> 11 raises the I_D 0.35 peak by only 1.4 %.
    from digitalmodel.geotechnical import spudcan as sc

    base = builder().INPUTS["spudcan_hu"]["profile"]
    low = sc.hu_peak_resistance_kpa(sc.SandOverClay(**{**base, "relative_density": 0.35}))
    high = sc.hu_peak_resistance_kpa(sc.SandOverClay(
        **{**base, "relative_density": 0.35, "log_crushing_strength_kpa": 11.0}))
    assert high / low - 1.0 == pytest.approx(0.0136, abs=5e-4)


def assert_spudcan_layered_oracle(data):
    # Revision AJ: stiff clay (su 60 kPa, 0-3 m, gamma' 8) over soft clay (su 20 kPa,
    # 3-20 m, gamma' 7), D 10 m, flat base. Soft clay general shear 6.34 x 20 = 126.8 kPa
    # is the support under the crust; crust general shear 6.34 x 60 = 380.4 kPa.
    # Weak-layer Eq. 6 punching: qnet = 126.8 + 3 x 60 x (3 - z) / 10, below 380.4.
    # Gross pressure in the crust: 126.8 + 18 (3 - z) + 8 z = 180.8 - 10 z kPa.
    # Below 3 m: 126.8 + 24 + 7 (z - 3) = 150.8 + 7 (z - 3) kPa.
    lay = data["spudcan_layered"]
    area = math.pi * 10.0**2 / 4.0
    pts = {round(p["depth_m"], 9): p for p in lay["points"]}
    for z in (0.0, 1.0, 2.0):
        assert pts[z]["pressure_kpa"] == pytest.approx(180.8 - 10.0 * z, rel=1e-12)
        assert pts[z]["branch"] == "clay_punching"
    for z in (3.0, 5.0, 10.0):
        assert pts[z]["pressure_kpa"] == pytest.approx(150.8 + 7.0 * (z - 3.0), rel=1e-12)
        assert pts[z]["branch"] == "clay_general_shear"
    for p in lay["points"]:
        assert p["load_kn"] == pytest.approx(p["pressure_kpa"] * area, rel=1e-12)
    # Peak at the mudline, trough at the interface, recovery 3 + 30 / 7 m.
    event = lay["events"][0]
    assert event["peak"]["load_kn"] == pytest.approx(180.8 * area, rel=1e-12)
    assert event["trough"]["depth_m"] == pytest.approx(3.0)
    assert event["drop_kn"] == pytest.approx(30.0 * area, rel=1e-12)
    assert event["drop_percent"] == pytest.approx(100.0 * 30.0 / 180.8, rel=1e-12)
    assert event["recovery_depth_m"] == pytest.approx(3.0 + 30.0 / 7.0, rel=1e-9)
    # Preload 15 000 kN exceeds the 14 200.0 kN peak: flagged, rests at 3 + (q - 150.8) / 7.
    heavy = lay["preloads"]["15000"]
    assert heavy["punch_through_flag"] is True
    assert heavy["preload_support_depth_m"] == pytest.approx(
        3.0 + (15000.0 / area - 150.8) / 7.0, rel=1e-9)
    # Preload 12 000 kN is below the mudline capacity: supported at the first depth.
    light = lay["preloads"]["12000"]
    assert light["punch_through_flag"] is False
    assert light["preload_support_depth_m"] == pytest.approx(0.0)


def test_committed_spudcan_layered_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_spudcan_layered_oracle(data)


def test_api_replay_spudcan_layered_match_hand_values():
    assert_spudcan_layered_oracle(builder().calculate())


def test_report_page_has_revision_aj_spudcan_layered_section():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("Spudcan layered envelope (revision AJ)", "Table 4bd.", "<td>AJ</td>"):
        assert marker in page


def test_surface_general_shear_fails_spudcan_layered_oracle():
    # Crust general shear (6.34 x 60 + 8 z) in place of Eq. 6 punching must fail.
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for p in data["spudcan_layered"]["points"]:
        if p["depth_m"] < 3.0:
            p["pressure_kpa"] = 380.4 + 8.0 * p["depth_m"]
    with pytest.raises(AssertionError):
        assert_spudcan_layered_oracle(data)

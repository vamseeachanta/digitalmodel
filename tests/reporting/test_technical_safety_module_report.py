# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the technical_safety module report (#7117).

Expected values are the closed forms H1 to H8 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_technical_safety_module_report.py"
REPORT = ROOT / "docs/reports/modules/technical_safety"
EXACT = {"rel": 1e-9, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("technical_safety_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: 0.5 x 5e6 kg x (1 + 0.1) x 2^2 / 1e6 against a synthetic 20 MJ.
    assert data["ship_impact"]["energy_MJ"] == pytest.approx(11.0, **EXACT)
    assert data["ship_impact"]["margin_MJ"] == pytest.approx(9.0, **EXACT)
    assert data["ship_impact"]["within_comparator"] is True
    # H2: 120 + 200/0.5; (600 - 120) x 0.5; 200/480.
    move = data["move_off"]
    assert move["time_to_reach_s"] == pytest.approx(520.0, **EXACT)
    assert move["distance_at_required_time_m"] == pytest.approx(240.0, **EXACT)
    assert move["time_margin_s"] == pytest.approx(80.0, **EXACT)
    assert move["required_average_speed_m_s"] == pytest.approx(200 / 480, **EXACT)
    # H3: pressurised -> jet; pool possible, enclosed -> ventilation-controlled pool.
    assert [(c["fire_type"], c["flux_kW_m2"], c["water_credit"]) for c in data["fire"]] == [
        ("jet", 300.0, False), ("pool_ventilation_controlled", 200.0, False)]
    # H4: 2.0 t >= 1.0 t, manned, manual start after 180 s.
    assert data["blowdown"]["required"] is True
    assert data["blowdown"]["start_delay_s"] == pytest.approx(180.0, **EXACT)
    # H5: linear heat-up 1e5 / (7850 x 500 x 0.01); 245 MPa reached at 387.5 C.
    rup = data["rupture"]
    rate = 1e5 / (7850 * 500 * 0.01)
    assert rup["status"] == "rupture"
    assert rup["hoop_stress_MPa"] == pytest.approx(10 * 0.49 / 0.02, **EXACT)
    assert rup["heating_rate_K_s"] == pytest.approx(rate, **EXACT)
    assert rup["time_to_rupture_s"] == pytest.approx(((400 - 245) / 0.4 - 20) / rate, **EXACT)
    assert rup["time_to_rupture_s"] == pytest.approx(144.244, abs=5e-4)
    # H6: DNV-RP-C204 (2010) Eq. (3.6), B = 0: c1 = 22, c2 = 0.55.
    dent = data["dent"]
    r_c = 355e6 * 0.025**2 / 4 * math.sqrt(1.0 / 0.025)
    assert dent["c1"] == pytest.approx(22.0, **EXACT)
    assert dent["c2"] == pytest.approx(0.55, **EXACT)
    assert dent["R_c_N"] == pytest.approx(r_c, **EXACT)
    assert dent["R_c_N"] == pytest.approx(350815.2, abs=0.1)
    assert dent["resistance_N"] == pytest.approx(22 * r_c * 0.1**0.55, **EXACT)
    assert dent["energy_J"] == pytest.approx(22 * r_c * 1.0 * 0.1**1.55 / 1.55, **EXACT)
    assert dent["inverse_dent_depth_m"] == pytest.approx(0.1, **EXACT)
    # H7: linear fender k = 20 MN/m, E = 0.5 MJ.
    fen = data["fender"]
    assert fen["linear_deflection_m"] == pytest.approx(math.sqrt(0.05), **EXACT)
    assert fen["linear_reaction_N"] == pytest.approx(math.sqrt(2e13), **EXACT)
    assert fen["linear_capacity_J"] == pytest.approx(10e6, **EXACT)
    # H8: F1 near-flat segment, 1 J left on 1 MN: u = 1e-6 m. F2 full triangle.
    assert fen["f1_second_segment_deflection_m"] == pytest.approx(1.0e-6, rel=1e-6)
    assert fen["f2_deflection_m"] == pytest.approx(0.9919800012391375, rel=1e-6)
    assert fen["f2_reaction_N"] == pytest.approx(0.0, abs=1.0)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["ship_impact"]["energy_MJ"] = 14.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_in_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_report_uses_no_bundled_standard_value():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Synthetic report basis" in page
    assert data["criteria"]["supply_vessel_collision_energy"] != 14.0


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_the_bound_source_bytes():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    reviewed = manifest["reviewed_sources"]
    assert set(reviewed) == set(module.SPEC.sources)
    changed = sorted(p for p in reviewed if reviewed[p] != manifest["sources"][p])
    assert changed == manifest["changed_since_review"] == [
        "src/digitalmodel/technical_safety/impact_absorption.py",
    ]
    try:
        module.kit.check_reviewed_revision(module.SPEC, dict(manifest, sources=reviewed))
    except LookupError as error:
        pytest.skip(str(error))


def test_unmanned_exemption_precedes_inventory(tmp_path):
    module = builder()
    module.INPUTS["blowdown"].update(normally_unmanned=True, hydrocarbon_volume_m3=4.0)
    assert module.calculate(tmp_path)["blowdown"]["required"] is False
    assert "normally unmanned and volume ≤ 5 m³" in (REPORT / "index.html").read_text()


def test_flux_has_no_edition_guard():
    page = (REPORT / "index.html").read_text()
    assert "EditionCriteria.require()" in page
    assert "Standalone heat flux inputs carry no edition check" in page

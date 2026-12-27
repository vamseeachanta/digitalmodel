# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the umbilicals module report (#7870).

Expected values are the section 5 hand calculations, never builder output.
All inputs are synthetic.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_umbilicals_module_report.py"
REPORT = ROOT / "docs/reports/modules/umbilicals"
EXACT = {"rel": 1e-12, "abs": 0}
G = 9.80665
PI = math.pi


def builder():
    spec = importlib.util.spec_from_file_location("umbilicals_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    s = data["sizing"]
    # Areas: core 0.0025 pi, elements 4 x 0.0001 pi + 2 x 0.000225 pi = 0.00085 pi.
    assert s["filler_area_m2"] == pytest.approx(0.00165 * PI, **EXACT)
    assert s["element_count"] == 6
    # Mass in units of pi: filler 1.5675, tubes 1.408, hoses 0.5, armour 2.6624, sheath 0.6498.
    assert s["mass_kg_m"] == pytest.approx(6.7877 * PI, **EXACT)
    assert s["outer_diameter_m"] == pytest.approx(0.120, **EXACT)
    assert s["weight_in_air_N_m"] == pytest.approx(6.7877 * PI * G, **EXACT)
    # Displaced water 0.12^2/4 x 1025 = 3.69 pi kg/m.
    assert s["weight_in_water_N_m"] == pytest.approx((6.7877 - 3.69) * PI * G, **EXACT)
    assert (s["packing_status"], s["standard_status"]) == ("NOT_EVALUATED", "NOT_EVALUATED")

    p = data["pressure"]
    pe = 1025 * G * 1000
    assert p["external_pressure_Pa"] == pytest.approx(pe, **EXACT)
    hp, lp = p["elements"]["hp"], p["elements"]["lp"]
    assert hp["burst"]["demand_Pa"] == pytest.approx(30e6 - pe, **EXACT)
    assert hp["burst"]["utilisation"] == pytest.approx((30e6 - pe) / 50e6, **EXACT)
    assert hp["burst"]["status"] == "PASS"
    assert hp["collapse"]["demand_Pa"] == 0 and hp["collapse"]["status"] == "PASS"
    assert lp["burst"]["demand_Pa"] == 0
    assert lp["collapse"]["demand_Pa"] == pytest.approx(pe - 5e6, **EXACT)
    assert lp["collapse"]["status"] == "NOT_EVALUATED"
    assert p["status"] == "NOT_EVALUATED"

    for depth, row in zip(data["inputs"]["sweep_depth_m"], data["depth_sweep"]):
        assert row["external_pressure_Pa"] == pytest.approx(1025 * G * depth, rel=1e-12, abs=1e-9)
    # At 3000 m, p_e = 30.155 MPa exceeds the 30 MPa tube pressure: burst 0, collapse 0.155 MPa.
    deep = data["depth_sweep"][-1]["elements"]["hp"]
    assert deep["burst"]["demand_Pa"] == 0
    assert deep["collapse"]["demand_Pa"] == pytest.approx(1025 * G * 3000 - 30e6, **EXACT)

    for t, row in zip(data["inputs"]["sweep_sheath_m"], data["sheath_sweep"]):
        od = 0.108 + 2 * t
        mass = (1.5675 + 1.408 + 0.5 + 2.6624) * PI + PI / 4 * (od**2 - 0.108**2) * 950
        assert row["outer_diameter_m"] == pytest.approx(od, **EXACT)
        assert row["mass_kg_m"] == pytest.approx(mass, **EXACT)
        assert row["weight_in_water_N_m"] == pytest.approx(
            (mass - 1025 * PI * od**2 / 4) * G, **EXACT)

    assert data["f1_refused_limit_values"] == ["True", "'5'"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["sizing"]["mass_kg_m"] = 21.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    pe = 1025 * G * 1000
    for text in (f"Total 6.7877π = {6.7877 * PI:.4f} kg/m",
                 f"= {(6.7877 - 3.69) * PI * G:.3f} N/m",
                 f"1025 × 9.80665 × 1000 = {pe:.2f} Pa",
                 f"/ 50 MPa = {(30e6 - pe) / 50e6:.6f}"):
        assert text in section, text


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)

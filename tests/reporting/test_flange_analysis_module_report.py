# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the flange_analysis module report (#7990).

Expected values are the hand calculations H1 to H7 of the report, section 5,
and the PVEng (2008) published values, never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_flange_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/flange_analysis"
EXACT = {"rel": 1e-12, "abs": 0}
# PVEng, Loads on Flanges - The ASME Way (2008), pp. 12-14.
PUBLISHED_LOADS = {"Wm1": 32941, "Wm2": 164849, "Am": 8.242, "Ab": 9.056}
PUBLISHED_STRESS = {"operating": {"S_H": 5945, "S_R": 1759, "S_T": 1444, "J": 0.094},
                    "seating": {"S_H": 28577, "S_R": 8454, "S_T": 6943, "J": 0.452}}


def builder():
    spec = importlib.util.spec_from_file_location("flange_analysis_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: b0 = 0.375 > 0.25 in.
    b = 0.5 * math.sqrt(0.375)
    G = 17.75 - 2 * b
    assert data["gasket"]["b"] == pytest.approx(b, **EXACT)
    assert data["gasket"]["G"] == pytest.approx(G, **EXACT)
    # H2: bolt loads and areas.
    loads = data["bolt_loads"]
    H, Hp = math.pi / 4 * G**2 * 100, 2 * b * math.pi * G * 3 * 100
    Wm2 = math.pi * b * G * 10000
    Am = max((H + Hp) / 20000, Wm2 / 20000)
    assert loads["H"] == pytest.approx(H, **EXACT)
    assert loads["Wm1"] == pytest.approx(H + Hp, **EXACT)
    assert loads["Wm2"] == pytest.approx(Wm2, **EXACT)
    assert loads["Am"] == pytest.approx(Am, **EXACT)
    assert loads["Ab"] == pytest.approx(16 * 0.566, **EXACT)
    for name, value in PUBLISHED_LOADS.items():
        assert loads[name] == pytest.approx(value, rel=0.001)
    # H3: seating moment.
    hG = (20.25 - G) / 2
    W = (Am + 16 * 0.566) * 20000 / 2
    assert data["moments"]["seating"] == pytest.approx(W * hG, **EXACT)
    assert data["moments"]["seating"] == pytest.approx(269196, rel=0.001)
    # H4: operating moment.
    HD = math.pi / 4 * 16**2 * 100
    R = (20.25 - 16) / 2 - 0.75
    hT = (R + 0.75 + hG) / 2
    Mo = HD * (R + 0.375) + (H - HD) * hT + Hp * hG
    assert data["moments"]["operating"] == pytest.approx(Mo, **EXACT)
    assert data["moments"]["operating"] == pytest.approx(55998, rel=0.001)
    # Published factors and stresses.
    for name, value in {"T": 1.765, "U": 6.877, "Y": 6.258, "Z": 3.246}.items():
        assert data["factors"][name] == pytest.approx(value, abs=0.0006)
    for condition, values in PUBLISHED_STRESS.items():
        for name, value in values.items():
            tol = {"abs": 0.0005} if name == "J" else {"rel": 0.001}
            assert data["conditions"][condition][name] == pytest.approx(value, **tol)
    assert data["governing"] == {"check": "seating.S_H", "n_checks": 13, "status": "pass",
                                 "utilization": pytest.approx(data["conditions"]["seating"]["S_H"] / 30000, **EXACT)}
    # H5: bolt-spacing factor.
    Bsc = math.sqrt(20.25 * math.sin(math.pi / 16) / (2 * 1.0 + 1.75))
    assert data["factors"]["Bsc"] == pytest.approx(Bsc, **EXACT)
    assert data["bolt_spacing"]["seating_S_H"] == pytest.approx(
        data["conditions"]["seating"]["S_H"] * Bsc, **EXACT)
    # H6: tapered hub approaches the straight-hub constants.
    near = data["taper_limit"]["1.0000100"]
    assert near["F"] == pytest.approx(0.908920, abs=1e-5)
    assert near["V"] == pytest.approx(0.550103, abs=1e-5)
    # H7: operating S_H proportional to P; limit 30000 psi near 504 psi.
    limit_p = 30000 / (data["conditions"]["operating"]["S_H"] / 100)
    assert 500 < limit_p < 550
    assert data["sweep"]["500"]["status"] == "pass" and data["sweep"]["550"]["status"] == "fail"
    # Stress crossover: constant seating S_H utilisation meets operating S_H near 480.47 psi,
    # below the bolt-area crossover, so operating S_H governs at 500 psi.
    cross_p = data["conditions"]["seating"]["S_H"] / (data["conditions"]["operating"]["S_H"] / 100)
    assert cross_p == pytest.approx(480.47, abs=0.01)
    assert data["sweep"]["300"]["governing_check"] == "seating.S_H"
    assert data["sweep"]["500"]["governing_check"] == "operating.S_H"
    assert data["sweep"]["550"]["governing_check"] == "operating.S_H"
    assert data["sweep"]["550"]["utilization"] == pytest.approx(
        data["conditions"]["operating"]["S_H"] * 5.5 / 30000, rel=1e-9)
    # F1: refusals are ValueErrors with a named reason.
    refusals = data["refusals"]
    assert "temperature_F" in refusals["temperature_F = true"]
    assert "design.P" in refusals["P = 10**400"]
    assert "mapping" in refusals["settings = []"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["moments"]["seating"] *= 1.01
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_hub_basis_and_conditional_pass():
    module = builder()
    summary, _, inputs = module.sections(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))[:3]
    assert "only with the assumed neck allowables and multiplier" in summary
    assert "S<sub>n</sub> = 20000 psi, sketch multiplier 1.5</td><td>Assumed" in inputs
    from digitalmodel.structural.flange_analysis.calculations import analyze

    case = copy.deepcopy(module.CASE)
    case["design"].update(Sn_seating=17100, Sn_operating=17100)
    with module._tracked_wiki():
        result = analyze(case)
    assert result["governing_utilization"] == pytest.approx(28576.515 / 25650)
    assert result["screening_status"] == "fail"


def test_sweep_inputs_include_both_failed_cases(monkeypatch):
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert "P = 100, 300, 500, 550, 600 psi" in module.sections(data)[2]
    assert [p for p, row in data["sweep"].items() if row["status"] == "fail"] == ["550", "600"]
    monkeypatch.setattr(module, "PRESSURES_PSI", [100.0, 550.0])
    assert "P = 100, 550 psi" in module.sections(data)[2]


def test_gasket_reference_is_distinct_from_bolt_loads():
    method = builder().sections(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))[3]
    assert "Table 2-5.2" in method.split("b = b0")[0]
    assert "App 2-5(c)" in method.split("outer diameter less 2b")[1].split("W<sub>m1")[0]
    assert "assumed pending licensed confirmation" in method


def test_rounding_basis_is_limited_to_operating_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    checks = builder().sections(data)[5]
    assert "Operating load and moment" in checks
    assert "seating load and moment agree" in checks
    assert round(data["bolt_loads"]["Wm2"]) == 164849
    assert round(data["moments"]["seating"]) == 269196


def test_operating_comparison_279():
    # PVEng p. 13 uses 0.785 and 3.14 for H and Hp, but π/4 for HD.
    b = math.sqrt(0.375) / 2
    G = 17.75 - 2 * b
    H = 0.785 * G**2 * 100
    Hp = 2 * b * 3.14 * G * 3 * 100
    HD = math.pi / 4 * 16**2 * 100
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    increase = 100 * (math.pi / 3.14 - 1)
    for key, worksheet in (("H", H), ("Hp", Hp), ("Wm1", H + Hp)):
        assert 100 * (data["bolt_loads"][key] / worksheet - 1) == pytest.approx(increase)
    loads = data["component_loads"]
    assert loads["HD"] == pytest.approx(HD, **EXACT)
    assert loads["HG"] == pytest.approx(data["bolt_loads"]["Hp"], **EXACT)
    HT = H - HD
    change = 100 * (loads["HT"] / HT - 1)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"H, H<sub>p</sub> and their sum W<sub>m1</sub> by about {increase:.2f} %" in page
    assert f"Both calculations give H<sub>D</sub> = {HD:,.3f} lbf" in page
    assert f"H<sub>T</sub> increases from {HT:,.3f} to {loads['HT']:,.3f} lbf ({change:.3f} %)" in page


def test_operating_comparison_requires_numeric_results():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["governing"]["n_checks"] = np.int32(13)
    assert "all 13 checks" in module.sections(data)[0]
    for invalid in (True, np.bool_(True), np.ma.masked, math.nan, None, np.timedelta64(1, "D"),
                    np.datetime64("2026-01-01"), 1j, "bad"):
        data["bolt_loads"]["Hp"] = invalid
        with pytest.raises((TypeError, ValueError), match="Hp"):
            module.sections(data)
    data["bolt_loads"].pop("Hp")
    with pytest.raises((TypeError, ValueError), match="Hp"):
        module.sections(data)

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
import re
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common.validate import non_negative, non_negative_values, positive

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_flange_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/flange_analysis"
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
    """Check the complete, finite PVEng result with five nonnegative sweep pressures."""
    tol = builder()
    exact = {"rel": tol.HAND_REL, "abs": 0}
    # H1: b0 = 0.375 > 0.25 in.
    b = 0.5 * math.sqrt(0.375)
    G = 17.75 - 2 * b
    assert data["gasket"]["b"] == pytest.approx(b, **exact)
    assert data["gasket"]["G"] == pytest.approx(G, **exact)
    # H2: bolt loads and areas.
    loads = data["bolt_loads"]
    H, Hp = math.pi / 4 * G**2 * 100, 2 * b * math.pi * G * 3 * 100
    Wm2 = math.pi * b * G * 10000
    Am = max((H + Hp) / 20000, Wm2 / 20000)
    assert loads["H"] == pytest.approx(H, **exact)
    assert loads["Hp"] == pytest.approx(Hp, **exact)
    assert loads["Wm1"] == pytest.approx(H + Hp, **exact)
    assert loads["Wm2"] == pytest.approx(Wm2, **exact)
    assert loads["Am"] == pytest.approx(Am, **exact)
    assert loads["Ab"] == pytest.approx(16 * 0.566, **exact)
    for name, value in PUBLISHED_LOADS.items():
        assert loads[name] == pytest.approx(value, rel=tol.PUBLISHED_REL)
    # H3: seating moment.
    hG = (20.25 - G) / 2
    W = (Am + 16 * 0.566) * 20000 / 2
    assert loads["W_seating"] == pytest.approx(W, **exact)
    assert data["moments"]["seating"] == pytest.approx(W * hG, **exact)
    assert data["moments"]["seating"] == pytest.approx(269196, rel=tol.PUBLISHED_REL)
    # H4: operating moment.
    HD = math.pi / 4 * 16**2 * 100
    R = (20.25 - 16) / 2 - 0.75
    hT = (R + 0.75 + hG) / 2
    Mo = HD * (R + 0.375) + (H - HD) * hT + Hp * hG
    assert data["component_loads"] == pytest.approx({"HD": HD, "HT": H - HD, "HG": Hp}, **exact)
    assert data["moment_arms"] == pytest.approx({"hD": R + 0.375, "hT": hT, "hG": hG}, **exact)
    assert data["moments"]["operating"] == pytest.approx(Mo, **exact)
    assert data["moments"]["operating"] == pytest.approx(55998, rel=tol.PUBLISHED_REL)
    # Published factors and stresses.
    for name, value in {"T": 1.765, "U": 6.877, "Y": 6.258, "Z": 3.246}.items():
        assert data["factors"][name] == pytest.approx(value, abs=tol.FACTOR_ABS)
    for condition, values in PUBLISHED_STRESS.items():
        for name, value in values.items():
            bounds = {"abs": tol.RIGIDITY_ABS} if name == "J" else {"rel": tol.PUBLISHED_REL}
            assert data["conditions"][condition][name] == pytest.approx(value, **bounds)
    # Straight hub, f = 1. Recompute the stress per unit moment without package factors.
    K = 22 / 16
    numerator = K**2 * (1 + 8.55246 * math.log10(K)) - 1
    T = numerator / ((1.04720 + 1.9448 * K**2) * (K - 1))
    U = numerator / (1.36136 * (K**2 - 1) * (K - 1))
    h0 = math.sqrt(16 * 0.75)
    d = U * h0 * 0.75**2 / 0.550103
    L = (1 + 1.75 * 0.908920 / h0) / T + 1.75**3 / d
    stress_per_moment = 1 / (L * 0.75**2 * 16)
    seating = W * hG * stress_per_moment
    operating = Mo * stress_per_moment
    assert data["conditions"]["seating"]["S_H"] == pytest.approx(seating, **exact)
    assert data["conditions"]["operating"]["S_H"] == pytest.approx(operating, **exact)
    assert data["governing"] == {"check": "seating.S_H", "n_checks": 13, "status": "pass",
                                 "utilization": pytest.approx(seating / 30000, **exact)}
    # H5: bolt-spacing factor.
    Bsc = math.sqrt(20.25 * math.sin(math.pi / 16) / (2 * 1.0 + 1.75))
    assert data["factors"]["Bsc"] == pytest.approx(Bsc, **exact)
    assert data["bolt_spacing"]["seating_S_H"] == pytest.approx(seating * Bsc, **exact)
    assert data["bolt_spacing"]["governing_utilization"] == pytest.approx(seating * Bsc / 30000, **exact)
    # H6: tapered hub approaches the straight-hub constants.
    near = data["taper_limit"]["1.0000100"]
    assert near["F"] == pytest.approx(0.908920, abs=tol.TAPER_ABS)
    assert near["V"] == pytest.approx(0.550103, abs=tol.TAPER_ABS)
    # H7: seating stress stays constant only until Wm1 overtakes Wm2.
    slope = positive("operating.S_H", data["conditions"]["operating"]["S_H"]) / 100
    cross_p = positive("seating.S_H", data["conditions"]["seating"]["S_H"]) / slope
    assert cross_p == pytest.approx(100 * W * hG / Mo, **exact)
    assert cross_p < 100 * Wm2 / (H + Hp)
    assert 30000 / slope == pytest.approx(100 * 30000 / operating, **exact)
    pressures = [100, 300, 500, 550, 600]
    assert non_negative_values("pressures_psi", data["inputs"]["pressures_psi"]).tolist() == pressures
    assert data["sweep"].keys() == {str(p) for p in pressures}
    for p in pressures:
        area = max(Wm2, (H + Hp) * p / 100) / 20000
        seating_p = (area + 16 * 0.566) * 10000 * hG * stress_per_moment
        operating_p = operating * p / 100
        expected = max(seating_p, operating_p) / 30000
        row = data["sweep"][str(p)]
        actual = non_negative(f"utilization at {p} psi", row["utilization"])
        assert actual == pytest.approx(expected, **exact), f"{p} psi"
        assert row["governing_check"] == ("operating.S_H" if operating_p > seating_p else "seating.S_H"), f"{p} psi"
        assert row["status"] == ("pass" if expected <= 1 else "fail"), f"{p} psi"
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


def test_sweep_inputs_include_both_failed_cases(tmp_path, monkeypatch):
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert "P = 100, 300, 500, 550, 600 psi" in module.sections(data)[2]
    assert [p for p, row in data["sweep"].items() if row["status"] == "fail"] == ["550", "600"]
    monkeypatch.setattr(module, "PRESSURES_PSI", [100.0, 550.0])
    data = module.calculate(tmp_path / "calc")
    assert data["inputs"]["pressures_psi"] == [100.0, 550.0]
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


@pytest.mark.parametrize("pressure", ["100", "300", "500", "550", "600"])
def test_regenerated_wrong_sweep_utilization_fails_hand_checks(tmp_path, monkeypatch, pressure):
    module = builder()
    data = module.calculate(tmp_path / "calc")
    row = data["sweep"][pressure]
    # Reproduce the reported substitution and probe the former 1e-9 tolerance at 550 psi.
    row["utilization"] = 0.01 if pressure == "500" else row["utilization"] * (1 + 1e-10)
    monkeypatch.setattr(module, "calculate", lambda scratch: data)
    module.build(tmp_path / "scratch", tmp_path / "out")
    rebuilt = json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8"))
    with pytest.raises(AssertionError, match=f"{pressure} psi"):
        assert_hand_values(rebuilt)


def test_sweep_checks_cover_labels_and_pressures():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for key, value in (("status", "pass"), ("governing_check", "seating.S_H")):
        wrong = copy.deepcopy(data)
        wrong["sweep"]["600"][key] = value
        with pytest.raises(AssertionError, match="600 psi"):
            assert_hand_values(wrong)
    data["sweep"].pop("100")
    with pytest.raises(AssertionError):
        assert_hand_values(data)


def test_pressure_tolerances_and_rounded_thresholds():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    worked, checks, results = builder().sections(data)[4:7]
    assert "each sweep utilisation" in checks
    assert "relative tolerance 1e-12" in checks
    assert "absolute tolerances" in checks
    assert "480.470 psi" in worked and "504.404 psi" in worked
    assert "480.47 psi" in results and "504.40 psi" in results
    for pressure, check, value, status in (
        (100, "seating.S_H", "0.952550", "pass"),
        (300, "seating.S_H", "0.952550", "pass"),
        (500, "operating.S_H", "0.991269", "pass"),
        (550, "operating.S_H", "1.090396", "fail"),
        (600, "operating.S_H", "1.189523", "fail"),
    ):
        assert f"<tr><td>{pressure}</td><td>{check}</td><td>{value}</td><td>{status}</td></tr>" in results


def test_report_refuses_invalid_numbers_and_a_missing_sweep_column():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for group, key in [
        (data["sweep"]["500"], "utilization"), (data["conditions"]["operating"], "S_H"),
        (data["bolt_loads"], "Am"), (data["governing"], "n_checks"),
        (data["taper_limit"]["1.0000100"], "F"),
    ]:
        original = group[key]
        for value in (True, np.bool_(False), np.ma.masked, np.ma.array(1, mask=True),
                      np.nan, np.inf, None, timedelta(days=1), datetime(2008, 1, 1),
                      np.timedelta64(1, "ns"), np.datetime64("2008-01-01"), 1+0j, "1x"):
            group[key] = value
            with pytest.raises((TypeError, ValueError), match=key):
                module.sections(data)
        group[key] = original
    for row in data["sweep"].values():
        row.pop("utilization")
    with pytest.raises(ValueError, match="utilization"):
        module.sections(data)


def test_report_rejects_invalid_sweep_and_taper_inputs(tmp_path, monkeypatch):
    module = builder()
    for name in ("PRESSURES_PSI", "TAPER_RATIOS"):
        for values in ([True], [np.nan], [], [np.timedelta64(100, "ns")], [None], ["100"]):
            with monkeypatch.context() as patch:
                patch.setattr(module, name, values)
                with pytest.raises(ValueError, match=name.lower()):
                    module.calculate(tmp_path / "calc")

    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for name in ("status", "governing_check"):
        with monkeypatch.context() as patch:
            patch.setitem(data["sweep"]["500"], name, "invalid")
            with pytest.raises(ValueError, match=name):
                module.sections(data)
    data["inputs"]["taper_ratios"] = [np.nan]
    with pytest.raises(ValueError, match="taper_ratios"):
        module.sections(data)


def test_sweep_pressure_domain():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    expected = module.sections(data)
    data["governing"]["n_checks"] = np.int64(13)
    pressures = data["inputs"]["pressures_psi"]
    data["inputs"]["pressures_psi"] = np.array(pressures, dtype=np.uint32)
    assert module.sections(data) == expected
    for invalid in ([np.nan] * len(pressures), [True, *pressures[1:]], np.ma.masked_all(5),
                    [np.timedelta64(100, "ns"), *pressures[1:]], ["100psi", *pressures[1:]]):
        data["inputs"]["pressures_psi"] = invalid
        with pytest.raises(ValueError, match="pressures_psi"):
            module.sections(data)


def test_flange_changelog_omits_discovery_count():
    fragment = ROOT / "changelog.d/7990-flange-analysis-module-report.md"
    source = fragment if fragment.exists() else ROOT / "CHANGELOG.md"
    entry = next(line for line in source.read_text(encoding="utf-8").splitlines() if "(#7990)" in line)
    assert not re.search(r"\b\d+ reports\b", entry)


def test_worked_calculation_marks_rounded_substitutions():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    worked = builder().sections(data)[4]
    assert "0.785398" not in worked
    assert "full precision" in worked
    assert "(π/4) × 16² × 100 ≈ 20106.193 lbf" in worked
    assert "max(32957.9, 164849.0)/20000 ≈ 8.242448 in²" in worked
    for paragraph in worked.split("<p>[H")[1:]:
        if not paragraph.startswith("6]"):
            assert "≈" in paragraph


def test_f1_distinguishes_temperature_echo_from_count_overflow():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    sections = module.sections(data)
    f1, rest = sections[7].split("F2 (open)")
    f2 = rest.split("F3 (open)")[0]
    assert "echoed <code>True</code>" in f1
    assert "1 °F" not in f1 and "1.0" in f1
    assert "_number" in f1 and "temperature_F" in f1
    assert "oversized integers" not in sections[0] + module.SPEC.changes[0]["change"]
    assert "bolts.count" in f2 and "10**400" in f2 and "OverflowError" in f2

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the process_piping module report (#7112).

Expected values are the closed forms H1 to H5 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_process_piping_module_report.py"
REPORT = ROOT / "docs/reports/modules/process_piping"
EXACT = {"rel": 1e-9, "abs": 0}
G = 9.80665


def builder():
    spec = importlib.util.spec_from_file_location("process_piping_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: 64 / Re.
    assert data["laminar_friction_factor"] == pytest.approx(0.064, **EXACT)
    # H2: K V^2 / (2 g).
    assert data["minor_loss_head_m"] == pytest.approx(0.5 * 4.0 / (2 * G), **EXACT)
    # H3: fixed f = 0.02, L/D = 1000, K = 2, Q = 0.01 m3/s.
    v = 0.01 / (math.pi * 0.1**2 / 4)
    vh = v * v / (2 * G)
    pf = data["fixed_f_pipe"]
    assert pf["velocity_m_s"] == pytest.approx(v, **EXACT)
    assert pf["friction_head_m"] == pytest.approx(0.02 * 1000 * vh, **EXACT)
    assert pf["minor_head_m"] == pytest.approx(2.0 * vh, **EXACT)
    assert pf["head_loss_m"] == pytest.approx(22.0 * vh, **EXACT)
    assert pf["slope_s_m2"] == pytest.approx(2 * 22.0 * vh / 0.01, **EXACT)
    # H4: (101325 - 2339) / (998 g) + 2.0 - 0.5; accepted against 1.1 x 3.0.
    npsha = (101325.0 - 2339.0) / (998.0 * G) + 2.0 - 0.5
    assert data["npsh"]["npsha_m"] == pytest.approx(npsha, **EXACT)
    assert data["npsh"]["npsha_m"] == pytest.approx(11.614, abs=5e-4)
    assert data["npsh"]["margin_m"] == pytest.approx(npsha - 3.0, **EXACT)
    assert data["npsh"]["acceptable"] is True
    # H5: 500000 / (1000 g) + 20 + 4.
    tdh = data["tdh"]
    assert tdh["pressure_head_m"] == pytest.approx(500000.0 / (1000.0 * G), **EXACT)
    assert tdh["tdh_m"] == pytest.approx(500000.0 / (1000.0 * G) + 24.0, **EXACT)
    assert tdh["tdh_m"] == pytest.approx(74.986, abs=5e-4)
    # F1: equivalent factor NaN, slope finite, no exception.
    assert data["f1_probe"] == {"equivalent_factor_is_nan": True, "slope_finite": True}


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["tdh"]["tdh_m"] = 70.986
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

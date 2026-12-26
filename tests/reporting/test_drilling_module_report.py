# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the well/drilling module report (#7856).

Expected values are the hand calculations H1 to H4 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_drilling_module_report.py"
REPORT = ROOT / "docs/reports/modules/drilling"
EXACT = {"rel": 1e-12, "abs": 1e-9}
G = 0.052
WD, TD, SHOE, MW, FG, HI, DH, DP = 5000.0, 20000.0, 15000.0, 14.0, 16.0, 500.0, 8.5, 5.0
RHO_I, RHO_SW, DMW, FHC = 2.0, 8.6, 0.5, 0.33


def builder():
    spec = importlib.util.spec_from_file_location("drilling_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def annulus(length):
    return math.pi / 4 * (DH**2 - DP**2) / 144 * length / 5.615


def assert_hand_values(data):
    # H1: pore pressure and shut-in surface pressure (negative: mud holds the well).
    assert data["bottom_hole_psi"] == pytest.approx(14040.0, **EXACT)
    assert data["shut_in_surface_psi"] == pytest.approx(-208.0, **EXACT)
    assert data["mud_column_holds_well"] is True
    # H2: mudline differential with the riser displaced to sea water.
    assert data["mudline_differential_psi"] == pytest.approx(1196.0, **EXACT)
    # H3: evacuation and shoe cases; full evacuation governs.
    assert data["masp_partial_psi"] == pytest.approx(3598.4, **EXACT)
    assert data["masp_full_psi"] == pytest.approx(11960.0, **EXACT)
    assert data["masp_shoe_psi"] == pytest.approx(1560.0, **EXACT)
    assert data["masp_psi"] == pytest.approx(11960.0, **EXACT)
    assert data["governing_case"] == "full_evacuation"
    # H4: annular volumes, exact 144 in²/ft² and 5.615 ft³/bbl.
    assert data["influx_volume_bbl"] == pytest.approx(annulus(HI), rel=1e-12)
    assert data["annulus_below_mudline_bbl"] == pytest.approx(annulus(TD - WD), rel=1e-12)
    assert data["shoe_broken_down"] is False
    # F1 (fixed, revision B): the signed shoe value is kept and flagged.
    assert data["f1_shoe_fg_below_mw_psi"] == pytest.approx(G * SHOE * (13.0 - MW), **EXACT)
    assert data["f1_shoe_broken_down"] is True
    # F2 (fixed, revision B): an overbalance of MW or more is refused.
    assert data["f2_overbalance_refusal"].startswith("ValueError: dMW_ob")


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["masp_full_psi"] = 12000.0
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


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    for text in (
        "0.052 × 13.5 × 20 000 = 14 040.000 psi",
        "= −208.000 psi",
        "= 1 196.000 psi",
        "= 11 960.000 psi",
        f"= {annulus(HI):.3f} bbl",
    ):
        assert text in section, text

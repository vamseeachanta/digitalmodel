# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision AB of the process_piping report: H23, ballast_list_trim of floater_screen.py (#7112).

One synthetic tank on a synthetic hull at half and full fill, by the
small-weight method with hydrostatics held at the reference draft. The hand
values are written out here; they are not read back from the module.
"""
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/process_piping"
REL = 1e-9


def hand_h23():
    """Hull 10000 t, KG 8 m, TCG 0, KM_T 10 m, LCF 50 m, MCT 1000 t m/m, TPM 100 t/m, LBP 100 m.
    Tank 100 m3 at 1.0 t/m3, centroid x 80, y 5, z 2 m; i_T 50 m4, i_L 200 m4."""
    steps = []
    for f in (0.5, 1.0):
        w = 100.0 * f  # 50 t, 100 t
        disp = 10000.0 + w
        kg = (10000.0 * 8.0 + w * 2.0) / disp
        tcg = w * 5.0 / disp
        part = 0 < f < 1
        fsc = 1.0 * 50.0 / disp if part else 0.0
        gm = 10.0 - kg - fsc
        mct = 1000.0 - (1.0 * 200.0 / 100.0 if part else 0.0)  # 998 part-filled
        trim = -w * (80.0 - 50.0) / mct  # negative: by the head
        sink = w / 100.0
        steps.append({"added_mass_t": w, "displacement_t": disp, "kg_m": kg, "tcg_m": tcg,
                      "free_surface_correction_m": fsc, "gm_t_m": gm,
                      "mct_effective_t_m_per_m": mct, "trim_change_m": trim, "sinkage_m": sink,
                      "draft_change_aft_m": sink + trim * 50.0 / 100.0,
                      "draft_change_fwd_m": sink - trim * 50.0 / 100.0,
                      "list_deg": math.degrees(math.atan2(tcg, gm))})
    return steps


def test_hand_values_as_printed():
    half, full = hand_h23()
    assert half["gm_t_m"] == pytest.approx(2.024876, abs=5e-7)
    assert half["trim_change_m"] == pytest.approx(-1.503006, abs=5e-7)
    assert half["list_deg"] == pytest.approx(0.70384, abs=5e-6)
    assert full["gm_t_m"] == pytest.approx(2.059406, abs=5e-7)
    assert full["trim_change_m"] == -3.0
    assert full["list_deg"] == pytest.approx(1.37704, abs=5e-6)


def check(result):
    assert [s["fill_fraction"] for s in result["steps"]] == [0.5, 1.0]
    for got, want in zip(result["steps"], hand_h23()):
        for key, value in want.items():
            assert got[key] == pytest.approx(value, rel=REL, abs=1e-12), key
        assert got["trim_status"] == "estimate" and got["list_status"] == "estimate"
    assert result["warnings"] == []


def test_delivered_results_match_h23():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["list_trim"])


def test_fresh_run_matches_h23():
    from digitalmodel.process_piping.floater_screen import ballast_list_trim

    check(ballast_list_trim(
        hydrostatics={"displacement_t": 10000.0, "kg_m": 8.0, "tcg_m": 0.0, "km_t_m": 10.0,
                      "lcf_m": 50.0, "mct_t_m_per_m": 1000.0, "tonnes_per_m_immersion": 100.0,
                      "lbp_m": 100.0},
        tanks=[{"name": "tank 1", "capacity_m3": 100.0, "density_t_m3": 1.0, "x_m": 80.0,
                "y_m": 5.0, "z_m": 2.0, "free_surface_inertia_m4": 50.0,
                "free_surface_inertia_long_m4": 200.0}],
        fill_fractions=[0.5, 1.0]))


def test_report_binds_list_trim_as_revision_ab():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H23]" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "AB" in [entry["revision"] for entry in changes]

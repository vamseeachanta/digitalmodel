# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7121)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_viv_screening_module_report.py"
REPORT = ROOT / "docs/reports/modules/viv_screening"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
YEAR_S = 365.25 * 24 * 3600
# DNV-RP-C203 (October 2011) Table 2-2, F1 in seawater with CP, as held in
# src/digitalmodel/fatigue/c203_sn_tables.py: m1 3, log a1 11.299, m2 5, knee 1e6.
KNEE_STRESS = 10 ** ((11.299 - 6.0) / 3.0)


def builder():
    spec = importlib.util.spec_from_file_location("viv_screening_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-9):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-15)


def f_pinned(n, length=60.0, od=0.2731, wall_id=0.2287, e=2.07e11, mass=180.0):
    inertia = math.pi * (od**4 - wall_id**4) / 64
    return n**2 * math.pi / (2 * length**2) * math.sqrt(e * inertia / mass)


def damage(stress, cycles):
    """Miner damage of one block on the bilinear F1 seawater-CP curve."""
    if stress >= KNEE_STRESS:
        return cycles * stress**3 / 10**11.299
    return cycles / (1e6 * (KNEE_STRESS / stress) ** 5)


def assert_oracle(data):
    ks = math.pi**2 * 1.8 * 0.01
    f1 = f_pinned(1)
    c = data["cross_flow"]
    m1, m2 = c["rows"][0], c["rows"][1]
    close(m1["f_n_Hz"], f1)
    close(m2["f_n_Hz"], 4 * f1)
    vr = 0.22 / (f1 * 0.2731)
    close(m1["Vr_lo"], vr)
    close(c["stability_parameter_Ks"], ks)
    ad = math.exp(-0.15 * ks) * (1 - ((vr - 6) / 2) ** 2)
    close(m1["A_over_D"], ad)
    stress = 2 * 45.0 * ad
    cycles = f1 * 0.05 * YEAR_S
    close(m1["stress_range_MPa"], stress)
    close(m1["cycles_per_year"], cycles)
    close(m1["damage_per_year"], damage(stress, cycles))
    close(c["screening_life_years"], 1 / damage(stress, cycles))
    assert c["screening_status"] == "fail" and c["lock_in_modes"] == [1, 2]
    assert c["required_life_years"] == 60.0
    assert (m2["cf_lock_in"], m2["il_lock_in"]) == (False, True)

    il = data["in_line"]
    r1 = il["rows"][0]
    vr = 0.05 / (f1 * 0.2731)
    close(il["model"]["K_sd"], ks / 1.15)
    onset = 1.0 / 1.1
    close(il["model"]["V_Rd_onset"], onset)
    amp = (vr * 1.1 - onset) / 10
    close(r1["il_A_over_D"], amp)
    s_il = 2 * 45.0 * amp * 1.3
    close(r1["il_stress_range_MPa"], s_il)
    close(r1["il_damage_per_year"], damage(s_il, cycles))
    close(il["screening_damage_rate_per_year"], damage(s_il, cycles))
    assert il["screening_status"] == "pass"

    lr = data["long_riser_unit_modal_stress_MPa"]
    for n in (1, 10, 20):
        close(lr[str(n)], 207e9 * 0.2667 * 1.3 * (n * math.pi / 1000.0) ** 2 / 1e6)
    close(lr["10"], 70.83313, rel=1e-6)  # tests/riser_capability/test_viv_long_riser_4868.py

    speeds = [p["speed_m_s"] for p in data["speed_sweep"]]
    assert speeds == data["inputs"]["sweep_speeds_m_s"]
    point = next(p for p in data["speed_sweep"] if p["speed_m_s"] == 0.22)
    close(point["screening_damage_rate_per_year"], c["screening_damage_rate_per_year"])


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["cross_flow"]["rows"][0]["damage_per_year"] *= 1.001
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

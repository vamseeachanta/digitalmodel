# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the screening.py report (#7104)."""

import hashlib
import importlib.util
import json
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_screening_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_screening"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_screening_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


# Constants of data/screening_defaults.yml, written out here independently of the module.
RHO20, ALPHA = 1.7241e-8, 3.93e-3        # copper, ohm m and 1/K
T_MAX, T_AMB, T_TH = 90.0, 30.0, 3.5     # deg C, deg C, K m/W
X_CABLE, VD_LIMIT = 1.0e-4, 5.0          # ohm/m, percent
C_FACTOR = 100.0                         # API RP 14E, field units
G = 9.80665
# NPS 2 and NPS 3 STD inside diameters, ASME B36.10M: 2.067 in and 3.068 in.
ID_NPS = {2.0: 2.067 * 0.0254, 3.0: 3.068 * 0.0254}


def cable_row(size_mm2, current, length_m, pf):
    r = RHO20 * (1.0 + ALPHA * (T_MAX - 20.0)) / (size_mm2 * 1e-6)
    amp = math.sqrt((T_MAX - T_AMB) / (r * T_TH))
    vd = math.sqrt(3.0) * current * length_m * (r * pf + X_CABLE * math.sqrt(1.0 - pf * pf))
    return r, amp, vd


def flow_row(d, case):
    q = case["rate_m3_per_day"] / 86400.0
    v = q / (math.pi * d * d / 4.0)
    re = case["density_kg_per_m3"] * v * d / case["viscosity_pa_s"]
    f = 0.25 / math.log10(case["roughness_m"] / (3.7 * d) + 5.74 / re ** 0.9) ** 2
    dpf = f * case["length_m"] / d * case["density_kg_per_m3"] * v * v / 2.0 / 1e3
    dpe = case["density_kg_per_m3"] * G * case["elevation_change_m"] / 1e3
    return v, dpf, dpe, case["inlet_pressure_kpa"] - dpf - dpe


def assert_oracle(data):
    cab, cc = data["cable"], data["cable_case"]
    current = cc["load_kw"] * 1e3 / (math.sqrt(3.0) * cc["line_voltage_v"] * cc["power_factor"])
    assert cab["current_a"] == pytest.approx(current, rel=1e-12)
    rows = {r["size_mm2"]: r for r in cab["candidates"]}
    for size in (95.0, 120.0):
        r, amp, vd = cable_row(size, current, cc["length_m"], cc["power_factor"])
        assert rows[size]["resistance_ohm_per_m"] == pytest.approx(r, rel=1e-12), size
        assert rows[size]["ampacity_a"] == pytest.approx(amp, rel=1e-12), size
        assert rows[size]["voltage_drop_v"] == pytest.approx(vd, rel=1e-12), size
    # 95 mm2 fails on ampacity, 120 mm2 passes both screens.
    assert rows[95.0]["ampacity_a"] < current < rows[120.0]["ampacity_a"]
    assert 100.0 * rows[120.0]["voltage_drop_v"] / cc["line_voltage_v"] < VD_LIMIT
    assert cab["selected"]["size_mm2"] == 120.0

    fl, fc = data["flowline"], data["flowline_case"]
    rho_lb_ft3 = fc["density_kg_per_m3"] * 0.3048 ** 3 / 0.45359237
    assert fl["erosional_velocity_m_per_s"] == pytest.approx(
        C_FACTOR / math.sqrt(rho_lb_ft3) * 0.3048, rel=1e-12)
    rows = {r["nps"]: r for r in fl["candidates"]}
    for nps, d in ID_NPS.items():
        v, dpf, dpe, arrival = flow_row(d, fc)
        assert rows[nps]["inner_diameter_m"] == pytest.approx(d, rel=1e-4), nps
        assert rows[nps]["velocity_m_per_s"] == pytest.approx(v, rel=1e-3), nps
        assert rows[nps]["dp_friction_kpa"] == pytest.approx(dpf, rel=1e-3), nps
        assert rows[nps]["dp_elevation_kpa"] == pytest.approx(dpe, rel=1e-12), nps
        assert rows[nps]["arrival_pressure_kpa"] == pytest.approx(arrival, rel=1e-3), nps
    assert rows[2.0]["arrival_pressure_kpa"] < fc["target_arrival_pressure_kpa"]
    assert rows[3.0]["arrival_pressure_kpa"] >= fc["target_arrival_pressure_kpa"]
    assert fl["selected"]["nps"] == 3.0

    p = data["probes"]
    assert p["resistance_nan_area"] == "nan"
    assert p["resistance_below_minus_234_5_c"] < 0.0
    assert p["ampacity_nan_temperature"] == "nan"
    assert p["voltage_drop_negative_reactance_v"] < 0.0
    assert p["size_cable_empty_defaults_selected_mm2"] == 120.0


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    row = next(r for r in data["cable"]["candidates"] if r["size_mm2"] == 120.0)
    row["ampacity_a"] *= math.sqrt(3.5 / 3.0)  # thermal resistance misread as 3.0 K m/W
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


@pytest.mark.parametrize("argument", ["", "   "])
def test_blank_output_dir_rejected_before_path_conversion(tmp_path, monkeypatch, argument):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), "--output-dir", argument])
    with pytest.raises(SystemExit) as exc:
        builder().main()
    assert exc.value.code == 2
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("name", ARTIFACTS)
def test_unrelated_target_prevents_all_writes(tmp_path, name):
    (tmp_path / name).write_bytes(b"unrelated")
    with pytest.raises(ValueError):
        builder().build(tmp_path)
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == {name: b"unrelated"}


@pytest.mark.parametrize("name", ["README.md", "manifest.json"])
def test_rebuild_preserves_edits(tmp_path, name):
    report = builder()
    report.build(tmp_path)
    report.build(tmp_path)  # An intact delivery can be refreshed.
    (tmp_path / name).write_bytes(b"edited")
    with pytest.raises(ValueError):
        report.build(tmp_path)
    assert (tmp_path / name).read_bytes() == b"edited"


def test_cable_scope_matches_configured_candidates():
    report = builder()
    data = report.calculate()
    sizes = [row["size_mm2"] for row in data["cable"]["candidates"]]
    assert (len(sizes), min(sizes), max(sizes)) == (21, 1.5, 1000)
    page = report.render(data)
    assert "configured subset of IEC 60228" in page
    assert "21 sizes from 1.5 to 1000 mm2" in page
    assert "every IEC 60228 size" not in page
    assert "for each IEC 60228 size" not in page


def test_oil_velocity_screen_is_an_assumption():
    report = builder()
    data = report.calculate()
    assert data["flowline_case"]["density_kg_per_m3"] == 850
    assert data["flowline"]["erosional_velocity_m_per_s"] == pytest.approx(4.1842, abs=5e-5)
    page = report.render(data)
    assert "API RP 14E two-phase correlation" in page
    assert "assumed screening criterion for single-phase oil" in page
    assert "API RP 14E erosional limit" not in page
    assert "assumed" in report.README and "single-phase oil" in report.README

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7119)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_materials_module_report.py"
REPORT = ROOT / "docs/reports/modules/materials"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
IN2_TO_M2 = 0.0254 ** 2
KG_M_TO_LB_FT = 0.3048 / 0.45359237


def builder():
    spec = importlib.util.spec_from_file_location("materials_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-15)


@pytest.fixture(scope="module")
def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def test_worked_example_matches_hand_arithmetic(results):
    w = results["worked"]
    # ASME B36.10M NPS 10 STD as tabulated in the module: 10.750 x 0.365 in.
    assert (w["od_in"], w["wt_in"]) == (10.75, 0.365)
    close(w["id_in"], 10.02)
    close(w["d_over_t"], 10.75 / 0.365)
    area = math.pi * 0.365 * (10.75 - 0.365)
    close(w["metal_area_in2"], area)
    close(w["weight_kg_m"], area * IN2_TO_M2 * 7850.0)
    # The module's lb/ft factor 0.671968994 is 2.8e-8 from the exact ratio.
    close(w["weight_lb_ft"], area * IN2_TO_M2 * 7850.0 * KG_M_TO_LB_FT, rel=1e-7)
    assert w["weight_lb_ft"] == pytest.approx(40.526, abs=5e-4)
    assert w["weight_kg_m"] == pytest.approx(60.310, abs=5e-4)
    bore = math.pi * 10.02 ** 2 / 4 * IN2_TO_M2
    close(w["internal_volume_m3_per_m"], bore)
    close(w["internal_volume_bbl_per_ft"], bore * 6.28981 * 0.3048)
    g = w["grade"]
    assert (g["smys_mpa"], g["smts_psl2_mpa"], g["smts_psl1_mpa"]) == (360.0, 460.0, 460.0)
    close(g["smys_psi"], 360.0 * 145.0377)
    assert g["legacy_smys_psi"] == 52000.0


def test_wall_sweep_rows_follow_the_closed_form(results):
    from digitalmodel.materials import available_schedules

    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "NPS 10 schedules listed in the catalog" in readme
    rows = results["wall_sweep"]
    assert {r["schedule"] for r in rows} == set(available_schedules(10))
    assert {r["schedule"] for r in rows} == {
        "SCH 20", "SCH 30", "SCH 40", "STD", "SCH 60", "XS", "SCH 80",
        "SCH 100", "SCH 120", "SCH 140", "XXS", "SCH 160"}
    for r in rows:
        d, t = r["od_in"], r["wt_in"]
        close(r["metal_area_in2"], math.pi * t * (d - t))
        close(r["weight_kg_m"], math.pi * t * (d - t) * IN2_TO_M2 * 7850.0)
    walls = [r["wt_in"] for r in rows]
    assert walls == sorted(walls)


def test_grade_counts_and_substring_finding(results):
    assert results["grade_counts"] == {
        "API 5L": 14, "IACS UR W11": 16, "EN 10025-2": 2,
        "EN 10025-3/-4 (unresolved)": 1,
        "ASTM A312": 5, "ASTM A790": 2}
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "2 EN 10025-2" in page
    assert "S420" in page and "unresolved" in page
    assert "3.000 mm ≤ t ≤ 16.000 mm" in page
    from digitalmodel.materials import by_standard
    assert len(by_standard("")) == 40  # finding F4, recorded open
    assert len(by_standard("A")) == 37


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_digests_bind_sources_and_artifacts():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name


def test_report_has_ten_sections_and_change_panel():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for n in range(1, 11):
        assert f'id="s{n}"' in page
    assert 'id="changes-panel"' in page
    assert "Revision history" in page


def test_f1_distinguishes_optional_nps_from_required_lookup_size():
    from digitalmodel.materials import LinePipe, get, od_for_nps

    assert LinePipe(10.75, 0.365, get("X52"), nps=None).nps is None
    with pytest.raises(TypeError, match="nps"):
        od_for_nps(None)
    page = builder().render(builder().calculate())
    assert "<code>nps=None</code> is valid for explicit dimensions" in page


def test_report_states_weight_conversion_tolerance(results):
    worked = results["worked"]
    exact = worked["weight_kg_m"] * KG_M_TO_LB_FT
    assert worked["weight_lb_ft"] == pytest.approx(exact, rel=1e-7)
    assert "1e-7 for lb/ft" in builder().render(results)

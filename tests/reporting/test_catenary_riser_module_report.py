# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7848)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_catenary_riser_module_report.py"
REPORT = ROOT / "docs/reports/modules/catenary_riser"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
G = 9.81


def builder():
    spec = importlib.util.spec_from_file_location("catenary_riser_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-9):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-9)


def weights():
    """Unit riser OD 0.508 m, ID 0.458 m, densities 7850/850/1025 kg/m^3."""
    steel = math.pi / 4 * (0.508**2 - 0.458**2) * 7850 * G
    contents = math.pi / 4 * 0.458**2 * 850 * G
    buoyancy = math.pi / 4 * 0.508**2 * 1025 * G
    return steel, contents, buoyancy, steel + contents - buoyancy


def catenary(h, z, w):
    a = h / w
    s = math.sqrt(z * (z + 2 * a))
    return {"catenary_parameter": a, "arc_length": s,
            "horizontal_offset": a * math.acosh(1 + z / a),
            "top_tension": h + w * z, "top_angle": math.degrees(math.atan2(h, w * s)),
            "max_curvature": w / h}


def assert_oracle(data):
    i = data["inputs"]
    assert (i["outer_diameter"], i["wall_thickness"], i["water_depth"]) == (0.508, 0.025, 1000.0)
    steel, contents, buoyancy, w = weights()
    ew = data["effective_weight"]
    close(ew["steel_weight"], steel)
    close(ew["contents_weight"], contents)
    close(ew["buoyancy"], buoyancy)
    close(ew["effective_weight"], w)
    # Engineering-basis worksheet (docs/engineering-basis.md), 6 decimals.
    assert ew["effective_weight"] == pytest.approx(2257.021972, abs=5e-7)
    for key, val in catenary(500000.0, 1000.0, w).items():
        close(data["worked"][key], val)
    assert data["worked"]["arc_length"] == pytest.approx(1201.275032, abs=5e-7)
    assert data["worked"]["horizontal_offset"] == pytest.approx(529.928323, abs=5e-7)
    assert data["worked"]["top_angle"] == pytest.approx(10.448701, abs=5e-7)
    for h, row in zip(i["sweep_horizontal_tension"], data["tension_sweep"], strict=True):
        for key, val in catenary(h, 1000.0, w).items():
            close(row[key], val)
    close(data["from_top_tension"]["horizontal_tension"], 500000.0, rel=1e-9)
    close(data["from_geometry"]["horizontal_tension"], 500000.0, rel=1e-5)
    # E4 module example: D 1 m, coated riser 0.3 m, foam 500, water 1025.
    assert data["module_force"] == pytest.approx(-3680.94717, abs=5e-6)
    close(data["module_force"], math.pi / 4 * (1.0 - 0.09) * (500 - 1025) * G)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_report_warns_against_short_riser_pass():
    arc = catenary(500_000, 1000, weights()[-1])["arc_length"]
    assert arc - 1100 == pytest.approx(101.275, abs=0.0005)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "converged=False" in page and "all_pass=True" in page
    assert f"{arc:.3f} m exceeds 1100 m" in page


def test_report_warns_about_integer_tension():
    top_kn = (500_000 + 1000 * weights()[-1]) / 1000
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "int32" in page and "29.865 kN" in page
    assert f"500.000 kN at touchdown and {top_kn:.3f} kN at the top" in page


def test_report_identifies_lazy_wave_touchdown_constraint():
    from digitalmodel.marine_ops.marine_analysis.catenary.lazy_wave import (
        LazyWaveConfiguration, LazyWaveSolver,
    )

    config = LazyWaveConfiguration(
        hangoff_angle=20, hangoff_below_msl=0, vertical_distance=1000,
        hog_bend_above_seabed=300, sag_bend_elevation=100,
        weight_without_buoyancy=1000, weight_with_buoyancy=-1000,
    )
    end = LazyWaveSolver().solve(config).buoyancy_to_touchdown
    # The segment starts at the catenary vertex, where dz/dx = sinh(0).
    a = end.bend_radius
    close(end.vertical_distance, 150)
    close(a * (math.cosh(end.horizontal_distance / a) - 1), 150)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "LazyWaveAnalyzer.analyze()</code> is quarantined" in page
    assert "LazyWaveSolver</code> also has a 0° touchdown angle" in page
    assert "where a non-zero angle exists" not in page


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["top_tension"] *= 1.001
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
